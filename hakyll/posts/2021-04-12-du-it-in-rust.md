---
title: "du it in Rust: async, tokio, streams, and surprises about perf"
category: rust, perf
---

"Rewrite it in Rust!" really picked up some steam and for a good reason: you get safety,
expressiveness... and often better performance too. One such project is [a rewrite][rust-coreutils]
of GNU coreutils in Rust. `coreutils` has been developed and improved over many years, so it'd be
interesting to see where the rewrite will land performance-wise.

In the meantime, I decided to **take the venerable `du` utility and re-implement it in
Rust**. Moreover, I wanted to take full advantage of Rust's "fearless concurrency" and use `async`
and `tokio` to extract more performance in a multi-core environment.

The short version of what happened: a 20-line blocking loop was only about 30% slower than `du`. The
straightforward async translation of that loop was 12 times slower than `du` on Linux and 74
times slower under WSL2. The carefully concurrent async version won only when the disk cache was
cold, or on Windows.

<!--more-->

*This post is the written version of [the video](#the-video). The code and the full benchmark
output are in the [rdu repository][rdu].*

# The plan

`du` calculates disk usage. I only wanted a subset of it: `du -hs <dir>`, which walks a directory
tree, adds up the sizes of all the files in it, and prints one human-readable total.

The plan was to implement this toy clone, `rdu`, three times:

1. **`rdu-sync`**: regular blocking APIs from the standard library.
2. **`rdu-async-seq`**: a straightforward conversion of the first version to async, using `tokio`.
3. **`rdu-async-par`**: more advanced machinery from the `futures` crate (streams,
   `FuturesUnordered`, `select!`) to extract more parallelism out of the async code.

Then benchmark all three against the real `du` and see how it goes.

All three share the command-line interface, which takes about two minutes to write with `clap`
(version `3.0.0-beta.2` at the time). The doc comments become the help text:

```rust
#[derive(Clap)]
#[clap(version = crate_version!(), author = crate_authors!())]
/// Calculate space usage of a directory tree
pub struct Opts {
    /// Directory to start from (default = current directory)
    pub dir: Option<PathBuf>,
    #[clap(short, long)]
    pub human_readable: bool,
    #[clap(short, long)]
    pub summarize: bool,
}
```

The two flags do nothing. They exist so that `rdu -hs dir` and `du -hs dir` can be invoked the
same way, which makes the benchmarks easier to set up.

# Version 1: blocking

The idea is simple. Keep a list of paths that still have to be looked at, starting with the root
directory. Take a path off the list and fetch its metadata. If it is a file, add its size to a
counter. If it is a directory, list it and put all its entries on the list. Repeat until the list
is empty.

```rust
fn calc_space_usage(path: PathBuf) -> Result<u64, io::Error> {
    let mut paths = vec![path];
    let mut size = 0;

    while let Some(path) = paths.pop() {
        let meta = fs::symlink_metadata(&path)?;
        let file_type = meta.file_type();

        if file_type.is_symlink() {
            // don't follow symlinks
        } else if file_type.is_dir() {
            let entries = fs::read_dir(&path)?;
            for entry in entries {
                let entry = entry?;
                paths.push(entry.path());
            }
        } else if file_type.is_file() {
            size += meta.len();
        }
    }

    Ok(size)
}
```

That is the whole implementation. A few things came up while writing it.

**`symlink_metadata` is a confusing name.** `std::fs` has two functions for fetching metadata.
`fs::metadata` follows symbolic links, so a link that points back up the tree would send this
loop around forever. `du` does not follow symlinks unless asked to, and neither should we. The
function that does not follow them is called `fs::symlink_metadata`. When I see that name I think
"metadata of a symlink", while in fact it means "metadata of a path, without following symlinks".

**The documentation of iterators makes you dig.** `fs::read_dir` returns a struct called
`ReadDir`. It is an iterator, and what I want to know is the type of its elements. I usually do
not care which exact struct implements the iterator. But the page for `ReadDir` does not show the
element type at first glance: you have to scroll to the trait implementations, find
`impl Iterator for ReadDir`, and expand it to see that the item is `io::Result<DirEntry>`. You
get used to it, but it is a lot of information that was not needed, in front of the one piece
that was.

**When the borrow checker complains, clone.** My first signature took `&Path`, and the queue was
a vector of references. But `entry.path()` returns an owned `PathBuf`, which cannot be pushed
into a vector of references. So the function takes a `PathBuf` and `main` clones the start
directory. You quickly learn that when you have a problem with the borrow checker you just
clone, or `Arc`, or `Rc`.

**The totals did not match `du` at first.** With the `humansize` crate for the output, `rdu`
reported a larger number than `du -hs` on the same directory. Different unit conventions
(powers of 10 or powers of 2) were my first guess, and they were not the cause. Hard links were:
`du` counts a file with several hard links once, and my loop counts it every time it meets it.
With `du -l`, which counts hard-linked files each time, the two numbers were close enough.

## How does it compare to du?

For benchmarks I used [`hyperfine`][hyperfine], one of the new generation of command-line tools
written in Rust. Its `-L` option takes a list of values for a parameter and runs the command once
per value, which is exactly what is needed to compare several binaries:

```bash
hyperfine -L exe du,target/release/rdu-sync '{exe} -hs ~/dev/rdu-test/'
```

The test directory holds checkouts of five large projects: the Linux kernel, the JDK, Emacs,
Dotty and rust-analyzer.

On native Linux with a warm disk cache, `du` took 262 ms and `rdu-sync` took 345 ms. So `du` is
about 1.3 times faster. For 20 lines of straightforward code, I think that is a good result.

# Version 2: async, the naive way

`tokio` has a file system module, `tokio::fs`, that mimics `std::fs` very closely but exposes
async functions. So the most direct translation is to replace `std::fs` with `tokio::fs` and
insert `.await` wherever the compiler asks for it:

```rust
async fn calc_space_usage(path: PathBuf) -> Result<u64, io::Error> {
    let mut meta_queue = vec![path];
    let mut size = 0;

    while let Some(path) = meta_queue.pop() {
        let meta = fs::symlink_metadata(&path).await?;
        let file_type = meta.file_type();

        if file_type.is_symlink() {
            // don't follow symlinks
        } else if file_type.is_dir() {
            let mut entries = fs::read_dir(&path).await?;
            while let Some(entry) = entries.next_entry().await? {
                meta_queue.push(entry.path());
            }
        } else if file_type.is_file() {
            size += meta.len();
        }
    }

    Ok(size)
}
```

The differences from the blocking version are minor:

- the function is `async`, and `main` is too. Rust's `main` cannot be async, so it is annotated
  with `#[tokio::main]`, a macro that generates a regular `main` which starts the tokio runtime
  and runs ours inside it;
- three `.await`s;
- a `while` loop where there was a `for` loop. `std`'s `ReadDir` is an iterator. Async Rust has
  no asynchronous iterators that a `for` loop understands, so tokio's `ReadDir` offers an async
  method `next_entry` to call in a loop.

## Why it cannot be faster

It would not be fair to expect better performance from this version. It does the same work in
the same order as the blocking one: one path at a time, each step waiting for the previous one.
Nothing runs concurrently. What it adds is overhead: every `.await` creates a future, yields
control to the tokio runtime, and causes context switches.

There is one more reason, which I did not go into in the video. Operating systems have
traditionally not offered asynchronous versions of calls like `stat` and `readdir`. Tokio's
documentation says that `tokio::fs` therefore runs the ordinary blocking calls on a separate
thread pool. So each `.await` here hands a tiny job to another thread and waits for the answer.

So I expected it to be slower. My guess, said out loud before the benchmark finished, was two or
three times slower.

It was not two or three times. I was recording under WSL2, and there the run took almost 20
seconds, against a third of a second for the blocking version. On native Linux the gap is
smaller but still large: 3.2 seconds against 0.35.

That is quite a tax.

# Version 3: async, concurrently

The naive version has three places where it waits:

1. fetching the metadata of a path;
2. opening a directory for listing;
3. getting the next entry of that listing.

The idea for the third version is to stop waiting for these one at a time. If there are a
thousand paths whose metadata we need, ask for all of them and handle each answer as it arrives.
This may burn more CPU cycles than the blocking version, but it should finish sooner.

## FuturesUnordered

The `futures` crate has the tool for this: `FuturesUnordered`. It is a collection of futures. You
push as many futures into it as you like, and it polls them all. It is also a stream, the async
counterpart of an iterator: asking it for the next item gives you the result of whichever future
finishes first.

So the vector of paths becomes a `FuturesUnordered` of *metadata requests in flight*. There is a
catch. The answer to a metadata request is the metadata alone, and if it describes a directory,
we need the path to list it. A small helper returns both:

```rust
async fn meta_with_path(path: PathBuf) -> io::Result<(PathBuf, Metadata)> {
    let meta = fs::symlink_metadata(&path).await?;
    Ok((path, meta))
}
```

## Directory listings as streams

The metadata requests now overlap, but walking over a directory's entries is still a loop that
waits for each entry in turn. To make the listings overlap with everything else, they have to
become something that can sit in a queue as well.

The `tokio-stream` crate has a wrapper, `ReadDirStream`, that turns tokio's `ReadDir` into a
stream. And any stream has a method `into_future`. It returns a future which, when it resolves,
gives a pair: the next element of the stream, and the rest of the stream. Calling `into_future`
on the rest gives the element after that, and so on.

This is exactly the shape we need. A second `FuturesUnordered`, the entry queue, holds one
"next entry, please" future per open directory. When one resolves, we get an entry and the tail
of that directory's stream. The entry's path goes to the metadata queue. The tail goes back into
the entry queue.

## select!

Now there are two queues, and we want to react to whichever has something ready first. The
`select!` macro from `futures` does that: it polls several futures or streams at once and runs
the branch of the one that resolves first. The `select_next_some` method on a stream exists
specifically for use inside `select!`.

```rust
async fn calc_space_usage(path: PathBuf) -> Result<u64, io::Error> {
    let mut meta_queue = FuturesUnordered::new();
    meta_queue.push(meta_with_path(path));

    let mut entry_queue = FuturesUnordered::new();

    let mut size = 0;

    loop {
        select! {
            resolved = meta_queue.select_next_some() => {
                let (path, meta) = resolved?;
                let file_type = meta.file_type();

                if file_type.is_symlink() {
                    // don't follow symlinks
                } else if file_type.is_dir() {
                    let entries = fs::read_dir(&path).await?;
                    let entry_stream = ReadDirStream::new(entries);
                    entry_queue.push(entry_stream.into_future());
                } else if file_type.is_file() {
                    size += meta.len();
                }
            },
            (entry, tail) = entry_queue.select_next_some() => {
                if let Some(Ok(entry)) = entry {
                    entry_queue.push(tail.into_future());
                    meta_queue.push(meta_with_path(entry.path()));
                }
            }
            complete => break,
        }
    }

    Ok(size)
}
```

<figure class="fig" id="rdu-loop">
<div class="fig-body">
<div class="rdu-loop">
<div class="queue">
<b>meta_queue</b>
<small>metadata requests in flight, one per path</small>
<ul>
<li>a <em>file</em> resolves: add its size to the total</li>
<li>a <em>directory</em> resolves: open it and put its listing in the entry queue <span class="to">→</span></li>
</ul>
</div>
<div class="queue">
<b>entry_queue</b>
<small>"next entry" requests in flight, one per open directory</small>
<ul>
<li><span class="to">←</span> an <em>entry</em> resolves: request its metadata</li>
<li>and put the <em>rest of the listing</em> back in this queue</li>
<li>the listing is <em>exhausted</em>: drop it</li>
</ul>
</div>
</div>
</div>
<figcaption>The two queues feed each other. <code>select!</code> handles whichever has an answer ready, so the program is never waiting on one request while others have finished. The loop ends when both queues are empty.</figcaption>
</figure>

Three details:

- An infinite `loop` needs a way out. `select!` has a special branch, `complete`, which is taken
  when all the streams are finished. That is where we `break`. Before I added it, the compiler
  pointed out that the final `Ok(size)` was unreachable.
- When the entry is `None`, the directory has no more entries, and its tail is not put back.
- Opening a directory, `fs::read_dir(&path).await`, is still awaited in place, inside the branch.
  Only metadata requests and "next entry" requests overlap.

## What it cost to write

This version is quite a bit more complex than the previous two, and writing it was not pleasant.

- rust-analyzer got lost inside `select!`. A large part of the function was underlined in red in
  the editor while being valid code that compiles and runs. Inferred types were not shown either.
- `rustfmt` does not format code inside `select!`.
- The types are complicated, and documentation tends to tell you the concrete struct a method
  returns (`Next`, `StreamFuture`) when what you want to know is what you get after `.await`.
- Macros seem to be the answer to everything in Rust. They do help with ergonomics sometimes, and
  sometimes they are just clunky to work with.

There is also a real problem in the design. It does so much concurrently that on a large enough
tree it can run out of file descriptors; the default limit is 1024 open files. The right fix is
some form of back pressure between the queues to keep the number of open directories bounded. I
did not want to complicate the code further.

# Benchmarks

All numbers in this section are from the [README of the repository][rdu]. They are `hyperfine`
means over 10 or more runs, on a 6-core AMD Ryzen 5 3600 with 64 GB of RAM and an NVMe SSD,
summing the same directory of five large source trees. The same machine ran native Linux
(kernel 5.11), WSL2 (kernel 4.19) and Windows 10. In each chart the fastest program is
highlighted.

## Native Linux, warm disk cache

<figure class="fig">
<div class="fig-body">
<div class="fang-bars">
<div class="row is-hl"><span class="name"><code>du</code></span><span class="bar"><i style="width:6.7%"></i><em>0.26 s</em></span></div>
<div class="row"><span class="name"><code>rdu-sync</code> <small>blocking</small></span><span class="bar"><i style="width:8.8%"></i><em>0.35 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-seq</code> <small>naive async</small></span><span class="bar"><i style="width:82%"></i><em>3.20 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-par</code> <small>concurrent async</small></span><span class="bar"><i style="width:29.9%"></i><em>1.17 s</em></span></div>
</div>
</div>
<figcaption>Native Linux, everything already in the disk cache. Mean wall-clock time; shorter is better.</figcaption>
</figure>

The blocking version is 1.3 times slower than `du`. The naive async version is 12 times slower
than `du`. I did not expect a speed-up from it, but 12 times is extreme.

The concurrent version is much faster than the naive one, at the expense of much more complex
code. It is still 4.5 times slower than `du` and more than 3 times slower than the 20-line
blocking loop. There was real effort put into that code, and it loses to the simplest thing that
could work.

## Native Linux, cold disk cache

The same benchmark, but the disk caches are dropped before every run (with
`echo 3 | sudo tee /proc/sys/vm/drop_caches`), so that metadata really has to be read from the
disk.

<figure class="fig">
<div class="fig-body">
<div class="fang-bars">
<div class="row"><span class="name"><code>du</code></span><span class="bar"><i style="width:40.7%"></i><em>2.50 s</em></span></div>
<div class="row"><span class="name"><code>rdu-sync</code> <small>blocking</small></span><span class="bar"><i style="width:42.6%"></i><em>2.62 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-seq</code> <small>naive async</small></span><span class="bar"><i style="width:82%"></i><em>5.04 s</em></span></div>
<div class="row is-hl"><span class="name"><code>rdu-async-par</code> <small>concurrent async</small></span><span class="bar"><i style="width:19.6%"></i><em>1.21 s</em></span></div>
</div>
</div>
<figcaption>Native Linux, disk caches dropped before each run. Mean wall-clock time; shorter is better.</figcaption>
</figure>

Now the concurrent version wins: it is twice as fast as both `du` and the blocking version. That
makes sense, since it has many requests to the disk in flight at once while the others wait for
each one in turn. I had hoped for more than twice, though.

The more interesting observation is that its time barely changed: 1.17 seconds warm, 1.21
seconds cold. It does not seem to care whether the data is cached. That makes it a good
candidate for cases where fetching metadata is slow, such as files on a remote file system.

## WSL2

WSL2 is real Linux, but it talks to a hypervisor and not to the hardware directly. I expected it
to be close to native Linux.

<figure class="fig">
<div class="fig-body">
<div class="fang-bars">
<div class="row is-hl"><span class="name"><code>du</code></span><span class="bar"><i style="width:1.1%"></i><em>0.24 s</em></span></div>
<div class="row"><span class="name"><code>rdu-sync</code> <small>blocking</small></span><span class="bar"><i style="width:1.5%"></i><em>0.32 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-seq</code> <small>naive async</small></span><span class="bar"><i style="width:82%"></i><em>17.72 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-par</code> <small>concurrent async</small></span><span class="bar"><i style="width:32.5%"></i><em>7.02 s</em></span></div>
</div>
</div>
<figcaption>WSL2, warm disk cache. Mean wall-clock time; shorter is better. The first two bars are barely visible at this scale.</figcaption>
</figure>

For `du` and the blocking version it is: their times are consistent with native Linux. The async
versions are devastatingly slow. The naive one is 74 times slower than `du` and 56 times slower
than the blocking version. The concurrent one is 29 times slower than `du`.

This is the environment I recorded the video in, which is why the numbers I react to on screen
are these. I do not know why async is *so* bad here. It could be WSL2, or the older kernel.

<figure class="fig">
<div class="fig-body">
<div class="fang-bars">
<div class="row is-hl"><span class="name"><code>du</code></span><span class="bar"><i style="width:17.1%"></i><em>4.82 s</em></span></div>
<div class="row"><span class="name"><code>rdu-sync</code> <small>blocking</small></span><span class="bar"><i style="width:18.3%"></i><em>5.16 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-seq</code> <small>naive async</small></span><span class="bar"><i style="width:82%"></i><em>23.18 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-par</code> <small>concurrent async</small></span><span class="bar"><i style="width:26.9%"></i><em>7.62 s</em></span></div>
</div>
</div>
<figcaption>WSL2, disk caches dropped before each run. Mean wall-clock time; shorter is better.</figcaption>
</figure>

With a cold cache under WSL2, even the concurrent version does not catch up with `du`. But again
its time hardly depends on the cache: 7.0 seconds warm, 7.6 seconds cold.

## Windows 10

There is no `du` on Windows, and I do not know how to clear the disk cache there, so this is a
limited set: the three versions of `rdu`, warm cache only.

<figure class="fig">
<div class="fig-body">
<div class="fang-bars">
<div class="row"><span class="name"><code>rdu-sync</code> <small>blocking</small></span><span class="bar"><i style="width:37.1%"></i><em>4.78 s</em></span></div>
<div class="row"><span class="name"><code>rdu-async-seq</code> <small>naive async</small></span><span class="bar"><i style="width:82%"></i><em>10.56 s</em></span></div>
<div class="row is-hl"><span class="name"><code>rdu-async-par</code> <small>concurrent async</small></span><span class="bar"><i style="width:25.7%"></i><em>3.31 s</em></span></div>
</div>
</div>
<figcaption>Native Windows 10, warm disk cache. Mean wall-clock time; shorter is better.</figcaption>
</figure>

A very different picture. The blocking version, which took a third of a second on Linux, takes
almost five seconds here, on the same hardware and the same files. It looks like Windows does
not optimise this kind of workload the way Linux does. The naive async version is still the
slowest, and the concurrent one is the best option on Windows: 1.45 times faster than blocking.

# Takeaways

**Async by default may be the wrong default.** I had an implicit assumption that async is better
than sync, all the time, period. In my projects I reached for async Rust and async APIs by
default, and assumed that blocking APIs were not worth trying. Reality proved to be more nuanced. A
20-line blocking implementation beats both async implementations in most of these benchmarks,
and the code is clearer. There are probably quite a few workloads like this one.

**The naive async trap is easy to fall into.** In this small program it was obvious that the
second version could not be faster: same sequential processing, plus overhead. In a larger
system it is much less obvious. It is easy to write this kind of naive async code for some piece
of functionality, and if it ends up on the critical path, the impact can be huge.

**Async Rust ergonomics are hit or miss.** Sometimes everything flows, and the code is easy to
write and easy to read. When you try something more complex, it gets ugly quickly: you lose IDE
support, the types get complicated, you need macros that are hard to understand, and you fight
the borrow checker more, because objects passed between async tasks have to be owned. Streams in
particular are not very ergonomic right now. I hope that gets better.

**Performance depends heavily on the platform.** Two things stand out from the benchmarks:

1. Synchronous file IO is very fast on Linux, and it is hard to beat `du`'s performance when the
   disk cache is warm. However, walking the directory tree concurrently can be beneficial when
   the metadata is not in memory and has to be fetched.
2. Results vary wildly across operating systems, and even between native Linux and the same
   Linux on a hypervisor, where the gap between blocking and naive async went from 9 times to 56
   times. There is no "one size fits all" solution. To build "the fastest cross-platform `du`",
   you would need to tune and benchmark the implementation for each platform and file system
   separately. That takes a lot of effort, but if you care, it has to become part of the process.

None of this is to say that Rust is to blame for the slow async versions. More likely it is me
and my implementation. If I did something stupid, let me know.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/35v9BO1g_mA" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

[rust-coreutils]: https://github.com/uutils/coreutils
[rdu]: https://github.com/artempyanykh/rdu
[hyperfine]: https://github.com/sharkdp/hyperfine

<style>
.rdu-loop { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); gap: 1.6rem; align-items: stretch; }
.rdu-loop .queue { border: 0.1rem solid var(--ink); background: #fff; padding: 1rem 1.2rem; }
.rdu-loop .queue b { display: block; font-family: "Source Code Pro", ui-monospace, Menlo, monospace; font-size: 1.4rem; }
.rdu-loop .queue small { display: block; margin-bottom: 0.6rem; }
.rdu-loop .queue ul { margin: 0; padding-left: 1.8rem; }
.rdu-loop .queue li { margin: 0.3rem 0; }
.rdu-loop .queue em { font-style: normal; font-weight: 600; }
.rdu-loop .to { color: var(--hl); font-weight: 600; }
@media (max-width: 640px) {
  .rdu-loop { grid-template-columns: minmax(0, 1fr); }
}
</style>
