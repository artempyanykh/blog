---
title: "EuroLLVM '26: Attack of the Clones: Speeding Up Coroutine Compilation"
category: compilers, performance
---

<div class="clones-post">

*EuroLLVM 2026: [talk slides](/talks/eurollvm26.html). This post is the longer-form version of the talk.*

**TL;DR:** Compiling C++ coroutines with full debug info made one LLVM pass, `CoroSplitPass`, 100× slower than with line tables only. The coroutine transformation itself was not the problem. The time went into cloning functions, where handling debug info metadata cost O(compile unit) per clone instead of O(function). After four iterations upstream the pass is 80× faster, and the fix sits in the generic cloning code, so every user of `CloneFunctionInto` gets it.

The fix that landed doesn't require caching, precomputed sets, or expensive traversals. It all reduced to a predicate.

<!--more-->

<style>
.clones-post h1 { margin-top: 4.2rem; border-bottom: 0.1rem solid #999; padding-bottom: 0.35rem; }
.clones-post h2 { margin-top: 3.2rem; }
.clones-fig { margin: 3rem 0 3.5rem; padding: 2.2rem 2rem 1.4rem; border: 0.1rem solid #bbb; background: #fafafa; box-sizing: border-box; text-align: left; hyphens: none; -webkit-hyphens: none; }
.clones-fig p { margin: 0; }
.clones-fig figcaption { max-width: 62rem; margin: 1.6rem auto 0; padding-top: 1rem; border-top: 0.1rem solid #ccc; text-align: center; font: italic 1.4rem/1.4 "Droid Serif", serif; color: #444; }
.clones-fig code { color: #174d61; }
.clones-fig .box { padding: 0.8rem 1rem; border: 0.1rem solid #888; background: #fff; }
.clones-fig .box b { display: block; font: 600 1.35rem "Source Code Pro", monospace; }
.clones-fig .box small { display: block; margin-top: 0.2rem; color: #666; font-size: 1.25rem; }
.clones-fig .box.cloned { border-color: #9b2c2c; }
.clones-fig .box.cloned b { color: #9b2c2c; }

.split { display: grid; grid-template-columns: minmax(14rem, 1fr) auto minmax(20rem, 1.6fr); gap: 1.6rem; align-items: center; }
.split .outputs { display: grid; gap: 0.7rem; }
.split .arrow { color: #666; font-size: 2rem; }

.ownership { display: grid; grid-template-columns: 1fr 1.4fr; gap: 1.6rem; align-items: start; }
.ownership .box { height: 100%; box-sizing: border-box; }
.ownership ul { margin: 0.6rem 0 0; padding-left: 1.8rem; font-size: 1.45rem; }

.steps-chart { display: grid; gap: 0.8rem; font-size: 1.45rem; }
.steps-chart .row { display: grid; grid-template-columns: 17rem 1fr 6rem; align-items: center; gap: 1rem; }
.steps-chart .row > span { text-align: right; line-height: 1.15; }
.steps-chart .row small { display: block; color: #666; font-size: 1.2rem; }
.steps-chart .row i { display: block; width: var(--value); min-width: 0.3rem; height: 1.5rem; border: 0.1rem solid #666; background: #d1d1d1; box-sizing: border-box; }
.steps-chart .row i.final { background: #315f70; }
.steps-chart .row > b { font-weight: normal; }
.steps-chart .row.reference { margin-top: 0.4rem; padding-top: 1rem; border-top: 0.1rem dashed #aaa; }

.clones-post .steps-table { margin: 2.5rem 0 2.8rem; overflow-x: auto; }
.clones-post table { width: 100%; border-collapse: collapse; font-size: 1.55rem; font-variant-numeric: tabular-nums; }
.clones-post th, .clones-post td { padding: 0.75rem 1.2rem; border-bottom: 0.1rem solid #ccc; text-align: right; }
.clones-post th:first-child, .clones-post td:first-child, .clones-post th:nth-child(2), .clones-post td:nth-child(2) { text-align: left; }
.clones-post thead { border-top: 0.2rem solid #333; border-bottom: 0.12rem solid #333; background: #f4f4f4; }
.clones-post tbody tr:last-child { border-bottom: 0.2rem solid #333; }

@media (max-width: 600px) {
  .clones-fig { padding: 1.2rem 1rem 1rem; }
  .split, .ownership { grid-template-columns: 1fr; }
  .split .arrow { transform: rotate(90deg); justify-self: center; }
  .steps-chart .row { grid-template-columns: 9rem 1fr 5rem; font-size: 1.25rem; }
  .steps-chart .row small { display: none; }
}
</style>

# Why we wanted `-g2`

Meta has a large C++ codebase and thousands of engineers who write, build, and debug it every day. C++20 coroutines are the standard way to write asynchronous code there, so a typical service source file is full of them. Developer infrastructure is centralized: a change to the default build flags is felt by everyone at once.

Development builds used `-g1`, which gives line tables: enough for a stack trace, not enough to inspect a variable. We wanted to switch them to `-g2`, full debug info, so that any binary a developer builds is debuggable out of the box.

That took work across the stack. Build-level optimizations, the Split DWARF rollout, and LLDB performance improvements were done. One item was left: sources with coroutines compiled two to three times slower with `-g2` than with `-g1`. Simulations showed a significant regression in end-to-end build times, so the switch was blocked on it.

# One pass was 100 times slower

Profiling pointed at a single pass. On a representative file, `CoroSplitPass` took about 3 ms with line tables and about 306 ms with full debug info. Across files the slowdown ranged from 10× to 100×, and on large modules with many coroutines it added over a minute to the compile.

More debug info means more work for the compiler, but not a hundred times more work in one pass. So what is `CoroSplitPass` doing that is so much more expensive with `-g2`?

# CoroSplit: one coroutine becomes many

The frontend emits a coroutine as one ordinary function with coroutine intrinsics marking where it suspends. `CoroSplitPass` turns that function into several (the figure below). The original becomes the *ramp*: the entry point, which runs until the first suspend. The rest of the body is copied out into a *resume* function, which is the state machine, plus *destroy* and *cleanup* functions.

<figure class="clones-fig">
<div class="split" role="img" aria-label="CoroSplit transforms the initial coroutine function in place into the ramp function and clones it three times to make the resume, destroy and cleanup functions.">
<div class="box"><b>coro</b><small>one function with coroutine intrinsics</small></div>
<div class="arrow">→</div>
<div class="outputs">
<div class="box"><b>coro (ramp)</b><small>transformed in place · runs until the first suspend</small></div>
<div class="box cloned"><b>coro.resume</b><small>clone + transform · the coroutine body as a state machine</small></div>
<div class="box cloned"><b>coro.destroy</b><small>clone + transform · destroys the coroutine state</small></div>
<div class="box cloned"><b>coro.cleanup</b><small>clone + transform · cleans up the coroutine's resources</small></div>
</div>
</div>
<figcaption>CoroSplit under the switch ABI, which is what C++ uses. Each of the three outlined functions starts life as a full clone of the original.</figcaption>
</figure>

Each of those three functions is made by cloning the whole original function with `CloneFunctionInto` and then cutting the clone down. That is three clones per coroutine.[^fn-abi] A file with hundreds of coroutines makes thousands of clones.

The profile showed that the slowdown was not in the coroutine transformation at all. It was in the cloning.

# Cloning a function means deciding what not to clone

Cloning instructions and basic blocks is the easy part. They have explicit owners: an instruction belongs to a block, a block belongs to a function. To clone a function you walk what it owns.

Debug info metadata is different. It is a graph of nodes that point at each other, with no owner recorded anywhere. A function's `DISubprogram` points to its compile unit and its type. Types point to their scopes and to other types. The compile unit points to its retained types, imported entities, enums, and globals. Whether a node "belongs" to a function is not stored. It has to be worked out from the shape of the graph.

The policy for cloning a function within a module is simple to state (the figure below): clone the function's own metadata, and keep everything else as it is.

<figure class="clones-fig">
<div class="ownership">
<div class="box cloned"><b>ours · clone</b>
<ul>
<li>the function's <code>DISubprogram</code></li>
<li>its lexical blocks</li>
<li>its local variables and locations</li>
</ul>
</div>
<div class="box"><b>not ours · keep as-is</b>
<ul>
<li>the <code>DICompileUnit</code></li>
<li>types</li>
<li>other subprograms, such as inlined callees, and their scopes</li>
<li>whatever else the compile unit retains: imports, enums, globals</li>
</ul>
</div>
</div>
<figcaption>The same-module cloning policy. The left column grows with the size of the function. The right column grows with the size of the whole compile unit.</figcaption>
</figure>

The policy is easy to state. Implementing it was expensive, because the only way to find out what is "not ours" was to traverse the graph.

# The root cause: O(compile unit) per clone

Before the fix, every clone went through three steps:

```cpp
// For each clone:

// 1. Traverse from the subprogram. This cascades into
//    processCompileUnit and pulls in everything.
DIFinder.processSubprogram(SP);  // O(CU)

// 2. Identity-map "not ours" into VMap
for (auto *Ty : DIFinder.types())
  VMap[Ty] = Ty;
for (auto *S : DIFinder.subprograms())
  if (S != SP)
    VMap[S] = S;
// ...more categories

// 3. Clone the function
CloneFunctionInto(NewFn, OldFn, VMap, ...);
```

`DebugInfoFinder` starts at the function's subprogram, follows the edge to the compile unit, and from there collects every type, subprogram, and global the unit knows about. The result is then written into `VMap`, the value map that tells the cloner what each old node maps to. A node mapped to itself is a node the cloner leaves alone.

Three things made this slow:

1.  The traversal covers the whole compile unit, however small the function is.

2.  It chases pointers across heap nodes scattered all over memory.

3.  The policy ends up baked into a mutable `VMap` that belongs to one clone, so nothing can be shared with the next one.

So a clone cost O(compile unit) when it should have cost O(function), and CoroSplit paid that three times per coroutine. With `-g1` the graph hanging off the compile unit is small, because line tables need no type descriptions. With `-g2` it describes every type in every header the file includes. That is the whole difference between 3 ms and 306 ms.

The clean fix would be to make metadata ownership explicit in the representation. That is a much larger project. I went for something that could land in pieces, and started with an [RFC][rfc].[^fn-rfc]

# Four iterations

The work went through three steps and one detour. The table gives the time in `CoroSplitPass` for the same sample file after each.

<div class="steps-table">

|        | Change                                        | CoroSplitPass | Speed-up |
|:-------|:----------------------------------------------|--------------:|---------:|
|        | Baseline: eager `VMap` pre-population         |        306 ms |       1× |
| Step 1 | Decouple the policy from the remapping state  |        221 ms |     1.4× |
| Step 2 | Reuse the policy across clones                |         68 ms |     4.5× |
| Detour | Cache it per module (superseded)              |         17 ms |      18× |
| Step 3 | Express the policy as a predicate             |        3.8 ms |      80× |

</div>

## Step 1: decouple the clone policy from the remapping state

The first change kept the traversal, but stopped writing its result into `VMap`.

Before, the identity nodes were inserted into `VMap` up front:

```cpp
// Insert identity nodes into VMap upfront
for (Node in FindDebugInfoToIdentityMap(Fn)) {
  VMap[Node] = Node;  // expensive tracking
}
CloneFunctionInto(NewFn, Fn, VMap, ...);
```

After, they live in a separate set that the cloner only reads:

```cpp
// Build the set separately (still O(CU))
IdentityMD = FindDebugInfoToIdentityMap(Fn);

// A new parameter flows through to ValueMapper,
// which identity-maps matching metadata on first use
CloneFunctionInto(NewFn, Fn, VMap, ..., &IdentityMD);
```

This helps for two reasons. Inserting metadata into `VMap` is expensive in itself, because the map keeps a tracking reference for every entry it holds. And a function only ever touches a small fraction of what the compile unit holds, so most of those insertions were for nodes the clone never looked at. With a separate set, `ValueMapper` maps a node to itself the first time it meets it, and never pays for the rest.

That took the pass from 306 ms to 221 ms. The traversal still ran once per clone. But the set is now immutable and separate from `VMap`, which means it can be shared. Step 2 depends on that.

## Step 2: reuse the policy across clones

All clones of one coroutine come from the same function and share the same module-level metadata. There is no reason to rebuild the set for each of them.

Before:

```cpp
for (CloneKind : {Resume, Destroy, Cleanup}) {
  // O(CU) traversal, once per clone!
  IdentityMD = CollectCommonDebugInfo(Fn);
  CloneFunctionInto(Clone, Fn, VMap, IdentityMD, ...);
}
```

After:

```cpp
// O(CU) traversal, once per coroutine
CommonDI = CollectCommonDebugInfo(Fn);

for (CloneKind : {Resume, Destroy, Cleanup}) {
  CloneFunctionInto(Clone, Fn, VMap, /*IdentityMD=*/CommonDI, ...);
}
```

The pass dropped to 68 ms, 4.5× faster than the baseline. But 63 of those 68 ms were now spent collecting the set. The traversal still ran once per coroutine, and hundreds of coroutines times O(compile unit) still adds up.

## Detour: cache it

The obvious next move was to stop traversing the compile unit per coroutine at all. I added a module-level analysis, `DebugInfoCacheAnalysis`, that walked each compile unit once and kept the resulting `DebugInfoFinder`. Each coroutine then copied the cached result and added its own function-local part.

It worked: 17 ms, 18× faster than the baseline. On the worst file I had, with hundreds of coroutines, time in coroutine processing went from 2 minutes 30 seconds to 9.5 seconds.

Then, in review, [\@felipepiovezan](https://github.com/felipepiovezan) asked how the cache gets invalidated. I did not have a clean answer. Passes add and remove debug info all the time, and a cache of "everything reachable from the compile unit" is stale as soon as one of them does. They say there are two hard problems in computer science, and I had just signed up for one of them.

The cache made the pass fast, but I had no sound way to keep it correct. That was a good reason to step back and ask why the set was needed in the first place.

## Step 3: express the policy as a predicate

By this point the set was only ever used for one thing: asking whether a node is in it. And the answer to that question does not need the set. Whether a node is "not ours" can be read off the node itself:

```cpp
auto createIdentityMDPredicate(const Function &F, Changes) {
  auto *SP = F.getSubprogram();
  return [=](const Metadata *MD) {
    if (isa<DICompileUnit>(MD) || isa<DIType>(MD))
      return true;
    if (auto *S = dyn_cast<DISubprogram>(MD))
      return S != SP;
    if (auto *LS = dyn_cast<DILocalScope>(MD))
      return LS->getSubprogram() != SP;

    return false;
  };
}
```

A compile unit is never ours. A type is not ours. A subprogram is ours only if it is the one being cloned, and a lexical block is ours only if it sits inside that subprogram. That is the same policy as before, written as a function from a node to a yes or no.

The interface change is one type: `const MetadataSetTy *IdentityMD` became `const MetadataPredicate *IdentityMD`, where `MetadataPredicate` is a `std::function<bool(const Metadata *)>`. That one change removes every expensive part:

-   the compile unit no longer has to be traversed up front;

-   no set has to be built or shared between clones;

-   no cache is needed, so nothing has to be invalidated; and

-   the cloner only asks about nodes it actually reaches, so the cost is back to O(function).

The pass now takes 3.8 ms. The sketch above is the version from the talk. The predicate in LLVM today has grown a few more cases, for local variables of other subprograms, static locals, and types declared inside the function being cloned. I come back to that in the takeaways.

# Results

`CoroSplitPass` on the sample file went from 306 ms to 3.8 ms, 80× faster (the figure below). With line tables only, the same pass takes about 3 ms. With full debug info the pass is now nearly as fast as with line tables.

<figure class="clones-fig">
<div class="steps-chart" role="img" aria-label="CoroSplitPass time on the sample file: baseline 306 milliseconds, step one 221, step two 68, the cache detour 17, step three 3.8. With line tables only the pass takes about 3 milliseconds.">
<div class="row"><span>Baseline <small>eager VMap</small></span><i style="--value:100%"></i><b>306 ms</b></div>
<div class="row"><span>Step 1 <small>decouple policy</small></span><i style="--value:72.2%"></i><b>221 ms</b></div>
<div class="row"><span>Step 2 <small>reuse policy</small></span><i style="--value:22.2%"></i><b>68 ms</b></div>
<div class="row"><span>Detour <small>cache</small></span><i style="--value:5.6%"></i><b>17 ms</b></div>
<div class="row"><span>Step 3 <small>predicate</small></span><i class="final" style="--value:1.24%"></i><b>3.8 ms</b></div>
<div class="row reference"><span><code>-g1</code> <small>line tables only</small></span><i style="--value:1%"></i><b>~3 ms</b></div>
</div>
<figcaption>Time in <code>CoroSplitPass</code> for one sample file compiled with full debug info, after each iteration. The last row is the same file with line tables only.</figcaption>
</figure>

The series landed upstream as a couple of dozen small pull requests between October 2024 and March 2025, most of them refactorings with no functional change that made room for the three that mattered.[^fn-prs] Early in the review I also ran the series, as it stood then, over a few thousand of our source files. Files without coroutines did not change. Files with coroutines compiled about 7% faster on average, and some of them 25%, 50%, and 65% faster.

# Not just coroutines

CoroSplit was the motivation, because it clones so much that the O(compile unit) cost became painfully visible. But the fix did not go into CoroSplit. It went into `CloneFunctionInto` and `ValueMapper`, the generic machinery for cloning a function within a module, and it needed no changes from callers.

So everything else that clones functions gets it too:

-   `FunctionSpecialization`, which IPSCCP runs in the default pipelines at `-O1` and above;

-   ThinLTO, which materializes imported function aliases by cloning; and

-   MemProf, which makes context-specific clones when it is enabled.

# Takeaways

**Cloning was cheap. Working out what to clone was expensive.** The O(compile unit) cost never came from copying a function. It came from working out, over and over, which metadata does not belong to the function, by walking the debug-info graph.

**Separate the remapping state from the clone policy.** While the policy lived inside `VMap` it was mutable, tied to one clone, and impossible to reuse. Once it moved out it became immutable, then shareable, and finally a predicate. Each step was only possible because of the one before.

**The underlying problem is still there.** LLVM still does not record which function a piece of metadata belongs to. The predicate answers "is this ours?" by looking at the kind of a node and at its scope, which is a heuristic with special cases. The extra cases the predicate has picked up since the talk are more of the same. The problem is 80× cheaper now, but it is not solved.

Thanks to [\@felipepiovezan](https://github.com/felipepiovezan) for reviewing the series, and for the invalidation question that made me rethink the cache.

## References and notes

[^fn-abi]: This is the switch ABI, which C++ uses. Other ABIs, such as Swift's retcon, may produce more clones per coroutine.

[^fn-rfc]: Artem Pianykh, "[RFC: Amortizing debug info processing cost in CoroSplit][rfc]," LLVM Discourse, September 2024.

[^fn-prs]: The [umbrella pull request][pr-umbrella] lists all of them. The three salient ones are [#118627][pr-step1], which identity-maps module-level debug info on first use (Step 1); [#129147][pr-pred], which replaces the set with a predicate in `ValueMapper`; and [#129148][pr-difinder], which replaces `DebugInfoFinder` in `CloneFunctionInto` with that predicate (together, Step 3).

[rfc]: https://discourse.llvm.org/t/rfc-amortizing-debug-info-processing-cost-in-corosplit/81275
[pr-umbrella]: https://github.com/llvm/llvm-project/pull/109032
[pr-step1]: https://github.com/llvm/llvm-project/pull/118627
[pr-pred]: https://github.com/llvm/llvm-project/pull/129147
[pr-difinder]: https://github.com/llvm/llvm-project/pull/129148

</div>
