---
title: Coding interview in Haskell (FAANG-style). Yay or nay?
category: haskell, career
---

Can Haskell be a practical language choice for passing a FAANG-style coding interview?
To find this out we're going to solve a typical interview problem in Haskell in 2 different ways:

- simple with recursion and persistent maps, and
- more advanced with mutable arrays and ST monad.

In both cases we're going to look at how straightforward the translation from the original idea to the code is.

<script src="/scripts/min-swaps.js" defer></script>

<!--more-->

*This post is the written version of [the video](#the-video) at the end.*

# Why the language matters

I have run quite a few coding interviews, and what I saw is that the choice of language can make
it or break it. I mean the FAANG style of interview here. Problems in these interviews are very
different from each other, but they tend to have one thing in common: an efficient solution
requires *mutating* some data. With data structures it is pointer fiddling. With dynamic
programming it is a memoisation table that gets filled in as you go.

Some languages are on the safe side of this. Java, Python, and even OCaml impose no restrictions
on what you can mutate. Haskell is on the other side of the spectrum: functions should be pure,
which means no mutation and no side effects.

But what if you are a Haskell enthusiast who also likes to live dangerously?

# The problem

The problem is [Minimum Swaps 2](https://www.hackerrank.com/challenges/minimum-swaps-2/problem)
from HackerRank. We are given an array of consecutive integers from 1 to *n*, without duplicates,
in some random order. We can swap any two elements. We need to find the minimum number of swaps
required to sort the array in ascending order.

For example, `4 3 1 2` needs three swaps, and `7 1 3 2 4 5 6` needs five.

This is a pretty typical interview problem. It has a nice recursive structure, and it needs one
optimisation to be solved efficiently.

# The idea

Start with the recursive structure. Assume that everything before index *i* is already sorted,
so those elements are in their final positions and we never have to look at them again. Now look
at index *i*:

- If it already holds the value *i*, the element is in the right place. Move on to the rest of the
  array.
- If it holds some other value *j*, find where *i* currently is, swap the two, add one to the
  number of swaps, and move on to the rest of the array.

The one operation that is not obvious is "find where *i* currently is". We want it to be quick.
Since the elements are exactly the integers from 1 to *n*, a second array can track positions:
`positions[v]` is the index at which value `v` currently sits. We fill it in with one pass over
the input, and we update it every time we swap.

<figure class="fig" id="swaps-fig" data-input="7 1 3 2 4 5 6">
<div class="fig-body">
<table class="swaps-static fig-mono">
<thead><tr><th>Index</th><th>Array after this step</th><th>What happens</th><th>Swaps</th></tr></thead>
<tbody>
<tr><td></td><td>7 1 3 2 4 5 6</td><td>the input</td><td>0</td></tr>
<tr><td>1</td><td><b>1</b> 7 3 2 4 5 6</td><td>7 is not 1; 1 is at index 2; swap</td><td>1</td></tr>
<tr><td>2</td><td>1 <b>2</b> 3 7 4 5 6</td><td>7 is not 2; 2 is at index 4; swap</td><td>2</td></tr>
<tr><td>3</td><td>1 2 <b>3</b> 7 4 5 6</td><td>3 is in place</td><td>2</td></tr>
<tr><td>4</td><td>1 2 3 <b>4</b> 7 5 6</td><td>7 is not 4; 4 is at index 5; swap</td><td>3</td></tr>
<tr><td>5</td><td>1 2 3 4 <b>5</b> 7 6</td><td>7 is not 5; 5 is at index 6; swap</td><td>4</td></tr>
<tr><td>6</td><td>1 2 3 4 5 <b>6</b> 7</td><td>7 is not 6; 6 is at index 7; swap</td><td>5</td></tr>
<tr><td>7</td><td>1 2 3 4 5 6 <b>7</b></td><td>7 is in place</td><td>5</td></tr>
</tbody>
</table>
</div>
<figcaption>The algorithm on <code>7 1 3 2 4 5 6</code>. One pass from left to right; every index is either already correct or fixed with one swap. The answer is 5.</figcaption>
</figure>

With two arrays and in-place updates this takes linear time. In Java or Python you would write it
down in a few minutes. Now let's do it in Haskell.

# Solution 1: recursion and persistent maps

The project is a plain `cabal init` with the stub code from HackerRank pasted into `Main.hs`. The
stub needs a few packages added to `build-depends`: `array`, `split` and `containers`. I also generated a local Hoogle database, so
that documentation was one search away. That turned out to be useful more than once.

A Haskell list is not something you can index or update efficiently. The simplest replacement for
"an array indexed by integers" in the standard libraries is `IntMap` from `containers`, so the
first solution uses two maps where the idea has two arrays:

```haskell
import Data.IntMap.Strict ((!))
import qualified Data.IntMap.Strict as IntMap
import Data.List (foldl')

minimumSwaps :: [Int] -> Int
minimumSwaps input =
  let indexedInput = zip [1 ..] input
      elements = IntMap.fromList indexedInput
      elementPositions = buildElementPositions indexedInput
      maxIdx = IntMap.size elements
      go numSwaps idx elements elementPositions
        | idx == maxIdx = numSwaps
        | elements ! idx == idx = go numSwaps (idx + 1) elements elementPositions
        | otherwise =
          let curEl = elements ! idx
              desiredElPosition = elementPositions ! idx
              updatedElPositions =
                IntMap.insert curEl desiredElPosition elementPositions
              updatedElementes = IntMap.insert desiredElPosition curEl elements
           in go (numSwaps + 1) (idx + 1) updatedElementes updatedElPositions
   in go 0 1 elements elementPositions
  where
    buildElementPositions indexedInput =
      foldl' (\acc (idx, el) -> IntMap.insert el idx acc) IntMap.empty indexedInput
```

Piece by piece:

- `zip [1 ..] input` pairs every element with its index, starting from 1.
- `elements` maps an index to the element at that index.
- `elementPositions` maps an element to its index. As always with lists, building it is a left
  fold: start from an empty map and insert one pair at a time.
- `go` is the iteration, written as a recursive function. Its arguments are the loop state: the
  number of swaps so far, the current index, and the two maps.

The three guards in `go` are the three cases of the idea. If we have reached the last index, we
are done and return the count. (The last index needs no check: when everything before it is in
place, the last element must be too.) If the current element is in place, recurse with the next
index and the same count. Otherwise do the swap and recurse with the count incremented.

The swap is where purity shows. A map cannot be updated in place. `IntMap.insert` returns a *new*
map, and the new maps are what gets passed to the recursive call.

One detail: only half of the swap is recorded. The code moves the current element to its new
index, but it never writes `idx` into `elements` at `idx`, and never updates the position of
`idx`. Neither is needed, because the iteration never looks back at an index it has passed.

After a solid round of testing in the REPL, I submitted it to HackerRank, and it passed all the
tests.

## Is that it?

That was not too bad. We solved the problem correctly, and in a purely functional way. But two
things are not quite right.

We used maps where the idea uses arrays. Lookups and inserts in a map are not constant time any
more; they are logarithmic. So this is not the solution we drew on the whiteboard, and its
complexity is harder to reason about. It is also slower than the two-array solution that you
could easily write in Java or Python.

Can we use some more advanced Haskell to implement the real two-array solution?

# Solution 2: mutable arrays and ST

Three pieces of the standard libraries are needed.

- **`MArray`** stands for *mutable array*. It is not a type. It is a type class: an interface that
  several kinds of mutable arrays implement. Its functions create, read and write arrays *inside
  some monad*.
- **`ST`** stands for *state transformer*. It is a monad that lets us run computations with side
  effects, such as writing to an array, and still present the whole thing to the outside world as
  a pure function. `runST` is the way out of it.
- **`STArray`** is one implementation of the `MArray` interface, a mutable array that lives in
  the `ST` monad.

With those, the solution looks like this:

```haskell
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.MArray
import Data.Array.ST (STArray)
import Data.STRef (modifySTRef, newSTRef, readSTRef)

minimumSwapsST :: [Int] -> Int
minimumSwapsST input = runST $ do
  let inputLen = length input
      bounds = (1, inputLen)
  elements <- newSTArray bounds input
  elementPositions <- newSTArray_ bounds
  -- Fill in element positions
  forM_ [1 .. inputLen] $ \idx -> do
    el <- readArray elements idx
    writeArray elementPositions el idx
  numSwaps <- newSTRef 0 -- need a mutable! counter
  forM_ [1 .. inputLen] $ \idx -> do
    el <- readArray elements idx
    when (el /= idx) $ do
      desiredElPosition <- readArray elementPositions idx
      writeArray elementPositions el desiredElPosition
      writeArray elements desiredElPosition el
      modifySTRef numSwaps (+ 1)
  readSTRef numSwaps
  where
    newSTArray :: (Int, Int) -> [Int] -> ST s (STArray s Int Int)
    newSTArray = newListArray

    newSTArray_ :: (Int, Int) -> ST s (STArray s Int Int)
    newSTArray_ = newArray_
```

The type signature is the same as before: a list of integers in, an integer out. All the
mutation is sealed inside `runST`.

Reading from the top:

- `elements` is a mutable array with bounds from 1 to the length of the input, filled from the
  input list.
- `elementPositions` is a mutable array with the same bounds, created uninitialised.
- There is no `for` loop in Haskell, but there is `forM_`, which runs a monadic action for every
  element of a list. The first `forM_` fills in the positions.
- The count of swaps has to be mutable too. In `IO` that would be an `IORef`; in `ST` the same
  thing is called an `STRef`, with `newSTRef`, `modifySTRef` and `readSTRef`.
- The second `forM_` is the main loop. `when` takes a condition and an action, and runs the
  action only if the condition holds. The action is the swap, with the same half-swap shortcut as
  in the first solution.
- The last line reads the counter, and that becomes the result of the whole function.

It passes the same tests in the REPL and on HackerRank.

## Why the two helper functions?

One thing stands out: `newSTArray` and `newSTArray_` do nothing. They are `newListArray` and
`newArray_` with a more specific type.

They are there for the type checker. `MArray` is an interface with several valid implementations.
When the code says `newListArray bounds input` and then only reads and writes through the
interface, nothing says *which* implementation to use. The compiler reports that it cannot infer
the type, and lists two instances that would both fit: `STArray`, and `STUArray`, where the U
stands for unboxed. Since both work, we have to pick one, and the specialised signatures are how
we pick.

# How direct was the translation?

Put the two solutions next to the idea.

The `ST` solution looks very close to what we drew on the whiteboard. It has regular loops and
in-place updates, and it is straightforward to read. Funnily enough, it also looks very close to
what you would write in an imperative language. It ticks all the boxes: it is straightforward,
it is aesthetically pleasing, and it should perform well.

That is, *if* you have figured out how to use mutable arrays and `ST`, and memorised the APIs.

The map solution needs less machinery, and anyone who has written a recursive function over a
list can follow it. But it is one step removed from the idea: the loop becomes recursion, the
arrays become maps, and the complexity changes with them.

# Yay or nay?

Should you use Haskell in coding interviews?

**If you are a Haskell expert**, you can do whatever you want. That's a no-brainer.

**If you are a Haskell enthusiast**, or one of the few who use Haskell at their day job, you
probably still want to practise solving interview problems *specifically in Haskell*. During the
interview you need all your mental bandwidth for the problem. You cannot afford to spend part of
it on accidental complexity, such as which function creates an array.

**If you are interested in Haskell but more interested in passing the interview**, then
something like Java, Scala, Kotlin, Python, or even C is a more practical choice.

# Next time

I made some vague claims about performance above, and guessing is not really part of a
performance story. In the [next post](/posts/2020-12-06-benchmarking-in-haskell.html) we write
benchmarks for both solutions, see what the actual numbers look like, and compare them with the
same algorithm in Rust.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/C3_HzCUMaGs" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

---

- Coding problem: [link to Hackerrank](https://www.hackerrank.com/challenges/minimum-swaps-2/problem).
- Source code of the solutions: [link to Github](https://github.com/artempyanykh/blog/tree/master/lab/coding-in-haskell).

<style>
.fig .swaps-static { width: 100%; border-collapse: collapse; }
.fig .swaps-static th, .fig .swaps-static td { padding: 0.4rem 0.8rem; border-bottom: 0.1rem solid var(--rule); text-align: left; }
.fig .swaps-static th { font-family: "Source Sans Pro", sans-serif; font-size: 1.2rem; letter-spacing: 0.08em; text-transform: uppercase; }
.fig .swaps-static b { color: var(--hl); }
.swaps-rows { display: grid; gap: 1.4rem; }
.swaps-row { display: grid; grid-template-columns: 13rem minmax(0, 1fr); gap: 1.2rem; align-items: center; }
.swaps-label b, .swaps-label small { display: block; font-family: "Source Sans Pro", sans-serif; }
.swaps-cells { display: flex; flex-wrap: wrap; gap: 0.5rem; }
.swaps-cell { display: grid; justify-items: center; min-width: 3.6rem; }
.swaps-cell small { font-size: 1.1rem; }
.swaps-cell span { display: block; width: 100%; box-sizing: border-box; padding: 0.4rem 0; text-align: center; border: 0.1rem solid var(--ink); background: #fff; }
.swaps-cell.is-sorted span { background: var(--wash); border-color: #999; color: var(--muted); }
.swaps-cell.is-cur span { border-color: var(--hl); box-shadow: inset 0 -0.4rem 0 var(--hl); color: var(--ink); font-weight: 600; }
.swaps-cell.is-other span { border-color: var(--warn); box-shadow: inset 0 -0.4rem 0 var(--warn); font-weight: 600; }
.swaps-count { margin: 1.6rem 0 0 !important; font-weight: 600; font-variant-numeric: tabular-nums; }
.swaps-note { margin: 0.6rem 0 1.4rem !important; min-height: 4.4rem; padding-left: 1.2rem; border-left: 0.3rem solid var(--hl); }
.swaps-note.is-done { font-weight: 600; }
@media (max-width: 640px) {
  .swaps-row { grid-template-columns: minmax(0, 1fr); gap: 0.4rem; }
}
</style>
