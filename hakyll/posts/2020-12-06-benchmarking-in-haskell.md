---
title: Benchmarking in Haskell (with a guest appearance from Rust)
category: haskell, rust, performance
---

Last time we implemented 2 different solutions for a coding interview problem: one that uses Data.Map and another one with MArray and ST. This time we'll benchmark those solution (and the one guest solution) and see how they compare to each other and to yet another solution written in Rust.

<!--more-->

*This post is the written version of [the video](#the-video) at the end.*

Six hundred nanoseconds: is it fast or is it slow? And when was the last time you guessed the
performance of a piece of code and were right? Guessing rarely works out, which makes
benchmarking an essential skill. In this post we set up a benchmark suite for a Haskell project
with `cabal` and the Criterion library, and then try to make sense of the numbers.

# The plan

In the [previous post](/posts/2020-11-23-coding-interview-in-haskell.html) we solved the
*Minimum Swaps 2* problem twice: with immutable maps and recursion, and with mutable arrays in
the `ST` monad. I claimed that the second one should be faster. Now we measure:

1. the map-based solution against the `ST`-based one;
2. both against the same algorithm written in Rust;
3. and a third Haskell solution. After the previous video was posted, Radu Grigore, who among
   other things proved that type checking in Java is undecidable, proposed
   [a solution](https://gist.github.com/rgrig/a8f18a7060171d8d41597c85bee4a3eb) that uses
   neither immutable maps nor mutable arrays and `ST`.

# Setting up benchmarks in Cabal

The project is the one from the previous post, with one change: the two solutions moved from
`Main` into their own module, `Swaps`, so that a benchmark can import them.

Cabal has built-in support for benchmarks. A benchmark is one more stanza in the `.cabal` file,
next to the executable. The executable and the benchmark need the same dependencies, so those go
into a `common` stanza that both import:

```
cabal-version:       2.4
name:                bench
version:             0.1.0.0
build-type:          Simple

common shared
  build-depends:       base >=4.13 && <4.14,
                       array,
                       split,
                       containers
  default-language:    Haskell2010

executable exe
  import:              shared
  main-is:             Main.hs
  other-modules:       Swaps, SwapsGrig

benchmark bench
  import:       shared
  type:       exitcode-stdio-1.0
  main-is:    Bench.hs
  other-modules:       Swaps, SwapsGrig
  build-depends: criterion, random-shuffle
```

One thing tripped me up. With the `cabal-version` that `cabal init` had generated, the shared
dependencies were not picked up and the build failed. Common stanzas need a newer format, and
setting `cabal-version: 2.4` fixed it.

`Bench.hs` needs a `main` function. With that in place, `cabal bench` builds the benchmark and
runs it. At this point it reports nothing, because no benchmarks are defined yet.

# What do we want to measure?

Before writing code, a short plan:

- There are two functions to benchmark, `minimumSwaps` and `minimumSwapsST`. Each gets its own
  group of benchmarks.
- Each function should run on inputs of different sizes: 10, 100 and 1000 elements.
- The input is a random shuffle of the numbers from 1 to *n*. Generating it must **not** be part
  of what is measured; it belongs to the setup. And since randomness is a side effect, the setup
  is an `IO` action.

# The Criterion API

[Criterion](https://hackage.haskell.org/package/criterion) has an online tutorial with a sample
`main` to start from. Four functions from the library cover the plan above:

| Function | What it does |
|---|---|
| `defaultMain` | Takes a list of benchmarks and runs them. This is the body of `main`. |
| `bgroup` | Takes a name and a list of benchmarks, and makes one benchmark that groups them. |
| `bench` | Takes a name and a `Benchmarkable`, and makes a benchmark. |
| `perRunEnv` | Takes an `IO` action that produces an environment, and a function that uses the environment. Makes a `Benchmarkable` in which only the function is timed, with a fresh environment for every run. |

The random inputs come from the
[`random-shuffle`](https://hackage.haskell.org/package/random-shuffle-0.0.4) package, whose
`shuffleM` is exactly what we need.

# Writing the benchmarks

```haskell
import Criterion
import Criterion.Main
import Swaps
import System.Random.Shuffle (shuffleM)

mkInput n = shuffleM [1 .. n]

mkBenchmarkable :: Int -> ([Int] -> Int) -> Benchmarkable
mkBenchmarkable n f = perRunEnv (mkInput n) $ \input -> return (f input)

mkBenchmark :: Int -> ([Int] -> Int) -> Benchmark
mkBenchmark n f = bench (show n) (mkBenchmarkable n f)

mkBenchGroup f groupName =
  bgroup groupName $ map (flip mkBenchmark f) [10, 100, 1000]

main :: IO ()
main =
  defaultMain [mkBenchGroup minimumSwaps "Map", mkBenchGroup minimumSwapsST "ST"]
```

The code is built bottom-up, one small function per concept:

- `mkInput n` produces a random shuffle of `[1 .. n]`. A quick check in the REPL shows a random
  list of length 10, as expected.
- `mkBenchmarkable n f` is the thing to be timed: the function `f` applied to an input of size
  `n`. The input is created by `mkInput n` outside of the timed part.
- `mkBenchmark n f` gives it a name. The size of the input is enough of a name.
- `mkBenchGroup f groupName` makes the three benchmarks for one function, for sizes 10, 100 and
  1000, and puts them into a named group.
- `main` runs one group per solution.

# Results: Map against ST

For an input of 10 elements, the map-based solution takes about 2 microseconds. From there it
scales more or less linearly with the size of the input.

The `ST`-based solution is faster, as hoped: about 560 nanoseconds for 10 elements.

Is that a lot? A rough calculation, and not a very scientific one, gives an idea. 560 nanoseconds
for 10 elements is 56 nanoseconds per element, which is roughly 100 to 150 CPU cycles. For one
step of a loop that reads and writes a few array cells, that seems a little excessive.

To find out whether it really is excessive, we need something to compare with.

# Rust: is it faster?

I wrote the same algorithm in Rust. I will not go into the details: it is very close to the
Haskell version, with the same two mappings, from positions to elements and the other way round.
The benchmark uses a Rust library that is, surprisingly, also called Criterion, and runs with
`cargo bench`. (The Rust code is not in the repository for this post, so there is no listing
here.)

| Input size | Rust |
|---|---|
| 10 | 85 ns |
| 100 | 439 ns |
| 1000 | about 3 µs |

85 nanoseconds for 10 elements is about 8 nanoseconds per element, or roughly 15 cycles. That is
much closer to what one would expect. It also means that the Haskell solution with mutable arrays
and `ST`, the advanced one, is five to six times slower than Rust.

# Unboxing: will it help?

Maybe there is an optimisation to be had. The `ST` solution creates its arrays as `STArray`, and
the documentation describes those as mutable, *boxed*, non-strict arrays. Boxed means that every
cell holds a pointer to a value and not the integer itself.

There is also `STUArray`, where the U stands for unboxed. Recall from the previous post that the
array type is chosen in exactly one place, the two specialised helper functions. So the change is
two type signatures:

```haskell
    newSTArray :: (Int, Int) -> [Int] -> ST s (STUArray s Int Int) -- was STArray
    newSTArray = newListArray

    newSTArray_ :: (Int, Int) -> ST s (STUArray s Int Int) -- was STArray
    newSTArray_ = newArray_
```

Everything compiles, and the benchmark for 10 elements now reports 539 nanoseconds where it
reported 564 before. That is not particularly faster.

So we benchmarked two solutions and tried to optimise one of them, with little success. The
Haskell solutions are reasonably fast, but not as fast as what we get in Rust.

# The guest solution

Is there hope for Haskell to be as fast as Rust, or faster? There was one more candidate: the
solution proposed by Radu Grigore.

```haskell
module SwapsGrig where

import Data.Array.Unboxed

imap :: (Int -> a -> b) -> [a] -> [b]
imap = m 1
  where
    m _ _ [] = []
    m i f (x : xs) = (f i x) : m (i + 1) f xs

swapsGrig :: [Int] -> Int
swapsGrig xs = n - cyclesCount
  where
    n = length xs
    bindings = imap (\i x -> (i, lookup i x)) xs
    lookup i x = if i <= x then x else lookup i (table ! x)
    table = array (1, n) bindings :: Array Int Int
    cyclesCount = length $ filter id $ imap (==) $ elems table
```

It takes a different route from mine. It never performs any swaps. It computes the answer as the
number of elements minus a count of cycles, and it gets that count from a single immutable array
whose cells are defined in terms of other cells of the same array, which laziness makes possible.
There is no mutation and no `ST` anywhere, and the whole solution is a dozen lines.

I copied it into a new module, `SwapsGrig`, added the module to the `.cabal` file, and added one
more group to the benchmark. The moment of truth: for 10 elements it takes about 1 microsecond.
That is better than the map-based solution, and slower than the one with mutable arrays.

To make sure I was not missing anything, I ran the `ST` group and the new group together as a
sanity check. The result held: about 540 nanoseconds for `ST`, and about 900 nanoseconds for the
solution based on immutable arrays.

I expected something a bit different, to be honest. It was still very exciting to see how these
solutions actually perform.

# Final results

<figure class="fig" id="hsbench-times">
<div class="fig-body">
<div class="fang-bars">
<div class="row"><span class="name">Haskell, <code>IntMap</code> <small>recursion, immutable maps</small></span><span class="bar"><i style="width:82%"></i><em>about 2 µs</em></span></div>
<div class="row"><span class="name">Haskell, immutable array <small>guest solution by Radu Grigore</small></span><span class="bar"><i style="width:36.9%"></i><em>about 900 ns</em></span></div>
<div class="row"><span class="name">Haskell, <code>STArray</code> <small>mutable boxed arrays, ST</small></span><span class="bar"><i style="width:23.1%"></i><em>564 ns</em></span></div>
<div class="row"><span class="name">Haskell, <code>STUArray</code> <small>mutable unboxed arrays, ST</small></span><span class="bar"><i style="width:22.1%"></i><em>539 ns</em></span></div>
<div class="row is-hl"><span class="name">Rust <small>same algorithm, two arrays</small></span><span class="bar"><i style="width:3.5%"></i><em>85 ns</em></span></div>
</div>
</div>
<figcaption>Time to solve <em>Minimum Swaps 2</em> for a random input of 10 elements, as reported by Criterion in the video; shorter is better.</figcaption>
</figure>

# Conclusion

We saw how to set up a benchmark suite for a Cabal project, how to use Criterion to run
micro-benchmarks, and how to make some sense of the numbers by turning them into time per element
and cycles per element.

The interesting result is that Haskell is plenty fast here, and still not as fast as Rust. I am
not trying to say that Haskell is inferior to Rust, or anything like that. But the gap is there,
and I did not find its cause. A good next step would be to look at the generated assembly and see
why the Haskell solution is slower. It is also possible that somebody can simply spot a mistake,
or suggest an optimisation that I missed. I do not have much experience optimising Haskell at
this level, so suggestions are very welcome.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/LS6JWwPddro" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

---

- Source code: [link to Github](https://github.com/artempyanykh/blog/tree/master/lab/benchmark-haskell).
- Cabal documentation about benchmarks: [link to docs](https://cabal.readthedocs.io/en/latest/cabal-package.html#benchmarks).
- Criterion documentation: [link to Hackage](https://hackage.haskell.org/package/criterion).
- `random-shuffle` documentation: [link to Hackage](https://hackage.haskell.org/package/random-shuffle-0.0.4).
- Guest solution by Radu Grigore: [link to GitHub Gist](https://gist.github.com/rgrig/a8f18a7060171d8d41597c85bee4a3eb).

<style>
#hsbench-times .fang-bars .row { grid-template-columns: 24rem minmax(0, 1fr); }
@media (max-width: 640px) {
  #hsbench-times .fang-bars .row { grid-template-columns: 13rem minmax(0, 1fr); }
}
</style>
