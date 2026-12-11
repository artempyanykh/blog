---
title: "EuroLLVM '25: Accidentally quadratic in compiler-rt/asan"
category: compilers, performance
---

<div class="asan-post">

*EuroLLVM 2025 lightning talk: [video][video], [slides][slides], [demo repository][repo]. This post is the longer-form version of the talk.*

**TL;DR:** A binary built with AddressSanitizer took seconds to print its first line, and without ASan it started instantly. All of that time went into one runtime function, `__asan_register_globals`. For every global that some other module had already defined, the ODR checker walked a linked list of *all* registered globals. In a small reproduction the fix, a map from ODR indicator to globals, took start-up from 5.7 seconds to 97 milliseconds.

<!--more-->

<style>
.asan-post h1 { margin-top: 4.2rem; border-bottom: 0.1rem solid #999; padding-bottom: 0.35rem; }
.asan-fig { margin: 3rem 0 3.5rem; padding: 2.2rem 2rem 1.4rem; border: 0.1rem solid #bbb; background: #fafafa; box-sizing: border-box; text-align: left; hyphens: none; -webkit-hyphens: none; }
.asan-fig figcaption { max-width: 62rem; margin: 1.6rem auto 0; padding-top: 1rem; border-top: 0.1rem solid #ccc; text-align: center; font: italic 1.4rem/1.4 "Droid Serif", serif; color: #444; }
.asan-fig code { color: #174d61; }
.asan-fig small { display: block; color: #666; font-size: 1.25rem; line-height: 1.3; }
.asan-fig .box { padding: 0.8rem 1rem; border: 0.1rem solid #888; background: #fff; }
.asan-fig .box b { display: block; font: 600 1.35rem "Source Code Pro", monospace; }

.asan-setup { display: grid; gap: 1.2rem; }
.asan-setup .main { justify-self: center; min-width: 26rem; text-align: center; }
.asan-setup .links { text-align: center; color: #666; font-size: 1.3rem; }
.asan-setup .libs { display: grid; grid-template-columns: repeat(5, 1fr); gap: 0.8rem; }
.asan-setup .libs .box { border-color: #9b2c2c; }
.asan-setup .libs b { color: #9b2c2c; }

.asan-bars { display: grid; gap: 0.8rem; font-size: 1.45rem; }
.asan-bars .row { display: grid; grid-template-columns: 13rem 1fr 7rem; align-items: center; gap: 1rem; }
.asan-bars .row > span { text-align: right; line-height: 1.15; }
.asan-bars .row i { display: block; width: var(--value); min-width: 0.3rem; height: 1.5rem; border: 0.1rem solid #666; background: #d1d1d1; box-sizing: border-box; }
.asan-bars .row i.final { background: #315f70; }

.asan-lookup { display: grid; gap: 2rem; }
.asan-lookup h4 { margin: 0 0 0.6rem; font: 600 1.3rem "Source Sans Pro", sans-serif; letter-spacing: 0.08em; text-transform: uppercase; color: #444; }
.asan-lookup .cells { display: flex; flex-wrap: wrap; gap: 0.3rem; align-items: center; }
.asan-lookup .cells i { width: 1.3rem; height: 1.3rem; border: 0.1rem solid #999; background: #e6e6e6; box-sizing: border-box; }
.asan-lookup .cells i.hit { border-color: #9b2c2c; background: #9b2c2c; }
.asan-lookup .cells span { color: #666; font-size: 1.3rem; padding: 0 0.3rem; }
.asan-lookup .buckets { display: grid; grid-template-columns: auto auto 1fr; gap: 0.6rem 1rem; align-items: center; font-size: 1.3rem; }
.asan-lookup .buckets code { font-size: 1.25rem; }
.asan-lookup .buckets .dim { opacity: 0.45; }

@media (max-width: 600px) {
  .asan-fig { padding: 1.2rem 1rem 1rem; }
  .asan-setup .libs { grid-template-columns: repeat(2, 1fr); }
  .asan-setup .main { min-width: 0; justify-self: stretch; }
  .asan-bars .row { grid-template-columns: 8rem 1fr 6rem; font-size: 1.25rem; }
  .asan-lookup .buckets { grid-template-columns: 1fr; gap: 0.3rem; }
  .asan-lookup .buckets .arrow { display: none; }
}
</style>

# Nothing happens for ten seconds

You build your binary with ASan and run it. Nothing happens for ten seconds. Then the program starts and behaves as usual. Without ASan the same binary starts instantly.

We kept seeing this at Meta on large binaries: seconds of start-up time, sometimes more than ten, before `main` was even entered. The natural reaction of a developer who sees that is "ASan is too slow, I'd better turn it off". That is the wrong outcome. We need ASan, so I went to look at where the time goes.

# A small reproduction

The production binaries are large and not something I can share, so I wrote a small program that has the same shape (the figure below). The [repository][repo] has everything needed to build it.

<figure class="asan-fig">
<div class="asan-setup" role="img" aria-label="A hello-world main program links against five shared libraries. Each library defines 50,000 globals with unique names and 3,000 globals whose names are the same in every library.">
<div class="box main"><b>main.cpp</b><small>prints one line · sets <code>detect_odr_violation=1</code></small></div>
<div class="links">links against ↓</div>
<div class="libs">
<div class="box"><b>lib1.so</b><small>50,000 unique globals<br>3,000 shared globals</small></div>
<div class="box"><b>lib2.so</b><small>50,000 unique globals<br>3,000 shared globals</small></div>
<div class="box"><b>lib3.so</b><small>50,000 unique globals<br>3,000 shared globals</small></div>
<div class="box"><b>lib4.so</b><small>50,000 unique globals<br>3,000 shared globals</small></div>
<div class="box"><b>lib5.so</b><small>50,000 unique globals<br>3,000 shared globals</small></div>
</div>
</div>
<figcaption>The reproduction. "Shared" globals have the same name and size in every library, so each of them is defined five times.</figcaption>
</figure>

The main program is a hello world. The only unusual part is the ASan option:

```cpp
#include <iostream>

int main(int argc, char *argv[]) {
    std::cout << "Hello EuroLLVM!" << std::endl;
}

extern "C" const char *__asan_default_options() {
    return "detect_odr_violation=1";
}
```

It links against five shared libraries. Each library is one generated source file with 50,000 globals whose names are unique to that library, and 3,000 globals whose names are the same in all five. That is 265,000 globals in total. Everything is built with `-fsanitize=address`.

It is simplified, but it is representative of what we have in production: many shared libraries, a lot of globals, and a non-trivial number of globals that are defined in more than one library.

On my machine this hello world takes 5.7 seconds to say hello.

# The profile: one function

`perf` leaves no room for interpretation:

```
Samples: 22K of event 'cycles:Pu', Event count (approx.): 22956920047
  Children    Self  Command       Shared Object         Symbol
+   99.81%   0.00%  before_patch  ld-linux-x86-64.so.2  _dl_start_user
+   99.42%   0.00%  before_patch  ld-linux-x86-64.so.2  _dl_init
+   99.42%   0.00%  before_patch  ld-linux-x86-64.so.2  call_init
-   99.42%   0.00%  before_patch  before_patch          __asan_register_elf_globals
   - __asan_register_elf_globals
        99.39% __asan_register_globals
+   99.39%  99.10%  before_patch  before_patch          __asan_register_globals
     0.38%   0.00%  before_patch  ld-linux-x86-64.so.2  _dl_start
```

99% of the samples are in `__asan_register_globals`, and all of them come from the dynamic loader running initialisers. This is why nothing is printed for so long: the time is spent before `main`.

ASan puts red zones around global variables to catch out-of-bounds accesses. For that to work, the runtime has to know about every instrumented global, so each module registers its globals when it is loaded. That registration is `__asan_register_globals`.

Inside the function, nearly all the time is in four instructions:

```
  0.02  810:   movq   0x8(%r15),%r15
  0.55         testq  %r15,%r15
  0.14       ↓ je     910
        81d:   movq   0x38(%r12),%rcx
  1.28         movq   (%r15),%rax
  9.71         cmpq   0x38(%rax),%rcx
 88.22       ↑ jne    810
```

Load a `next` pointer, check it for null, load a field through it, compare, loop. Is this a linked list? It is.

# How ASan checks globals for ODR violations

The loop belongs to the ODR checker. The One Definition Rule says, roughly, that a global variable must have exactly one definition in the program. If two shared libraries each define a global with the same name, the dynamic linker picks one and both libraries use it. If the two definitions have different sizes, one library will read or write past the end of the variable it actually got. ASan can detect this at registration time.

The check works through an *ODR indicator*.[^fn-indicator] For each externally visible global the compiler emits a one-byte companion symbol, which is also externally visible. Because of that, every module that defines a global named `foo` ends up pointing at the same indicator byte. Registration then does the following:

1.  If the indicator says "unregistered", this is the first definition. Mark it as registered and return.

2.  Otherwise some module has already registered a global with this name. This is a potential violation, and the checker needs to find the earlier definitions to compare against.

What counts as a violation depends on the `detect_odr_violation` flag. With `2`, the upstream default, any second definition is reported. With `1`, a second definition is reported only if its size differs. The reproduction uses `1`, and so do we, because same-size duplicates are common in a large codebase and are mostly harmless.

# The culprit: one scan of all globals per duplicate

Here is how the checker found the earlier definitions:

```cpp
static void CheckODRViolationViaIndicator(const Global *g) {
  // ...
  u8 *odr_indicator = reinterpret_cast<u8 *>(g->odr_indicator);
  if (*odr_indicator == UNREGISTERED) {
    *odr_indicator = REGISTERED;
    return;
  }
  // If *odr_indicator is DEFINED, some module have already registered
  // externally visible symbol with the same name. This is an ODR violation.
  for (const auto &l : list_of_all_globals) {
    if (g->odr_indicator == l.g->odr_indicator &&
        (flags()->detect_odr_violation >= 2 || g->size != l.g->size) &&
        !IsODRViolationSuppressed(g->name)) {
      ReportODRViolation(g, FindRegistrationSite(g), l.g,
                         FindRegistrationSite(l.g));
    }
  }
}
```

A potential violation triggers an iteration over the list of *all* globals registered so far, looking for the few that share the indicator.

The intent, I think, was that this path is rare: you hit it once, ASan prints a report, and the process dies. With `detect_odr_violation=1` and same-size duplicates it is not rare at all. Nothing is reported, the process keeps going, and every duplicate pays for a full walk of the list.

In the reproduction, `lib1.so` registers its globals on the fast path. Each of the other four libraries has 3,000 globals whose indicator is already set, which makes 12,000 walks. By then the list holds between 50,000 and 265,000 nodes. That comes to roughly two billion steps, and each step follows a pointer to a node that is probably not in the cache.[^fn-estimate]

If a fixed fraction of N globals are duplicates, the work is O(N²). Nobody set out to write a quadratic algorithm here. It became one by accident, when a path that was supposed to be exceptional turned out to be the common one.

# The fix: a map from indicator to globals

The checker only ever wants the globals that share one indicator. So keep them where they can be found directly: a map from the indicator's address to the list of globals registered with it (the figure below).

<figure class="asan-fig">
<div class="asan-lookup" role="img" aria-label="Before the fix, finding the earlier definitions of a global meant walking a list of all 265,000 registered globals. After the fix, a hash map keyed by the ODR indicator leads directly to the short list of globals with the same name.">
<div>
<h4>Before: walk the list of all globals</h4>
<div class="cells"><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i class="hit"></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i class="hit"></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><i></i><span>… up to 265,000 nodes</span></div>
</div>
<div>
<h4>After: look up the indicator</h4>
<div class="buckets">
<code class="dim">indicator of shared_0</code><span class="arrow dim">→</span><div class="cells dim"><i></i><i></i></div>
<code>indicator of shared_1</code><span class="arrow">→</span><div class="cells"><i class="hit"></i><i class="hit"></i><span>only the globals named <code>shared_1</code></span></div>
<code class="dim">indicator of unique_1_0</code><span class="arrow dim">→</span><div class="cells dim"><i></i></div>
</div>
</div>
</div>
<figcaption>Registering the third definition of <code>shared_1</code>. The two earlier definitions are marked. The old code visits every node to find them; the new code visits two.</figcaption>
</figure>

The core of the patch:

```cpp
typedef DenseMap<uptr, ListOfGlobals> MapOfGlobals;
static MapOfGlobals map_of_globals_by_indicator;

static void CheckODRViolationViaIndicator(const Global *g) {
  // ...
  ListOfGlobals &relevant_globals =
      map_of_globals_by_indicator[g->odr_indicator];

  u8 *odr_indicator = reinterpret_cast<u8 *>(g->odr_indicator);
  if (*odr_indicator == REGISTERED) {
    // If *odr_indicator is REGISTERED, some module have already registered
    // externally visible symbol with the same name. This is an ODR violation.
    for (const auto &l : relevant_globals) {
      if ((flags()->detect_odr_violation >= 2 || g->size != l.g->size) &&
          !IsODRViolationSuppressed(g->name))
        ReportODRViolation(g, FindRegistrationSite(g), l.g,
                           FindRegistrationSite(l.g));
    }
  } else {  // UNREGISTERED
    *odr_indicator = REGISTERED;
  }

  AddGlobalToList(relevant_globals, g);
}
```

The loop is the same loop. It now runs over the globals with the same name, which in practice is a handful, and no longer over everything. The price is a map entry and a list node per checked global.

The [pull request][pr] is 95 lines added and 12 removed, test included. It was my first patch to LLVM, and it was merged on 1 August 2024, four days after I opened it.[^fn-pr] Two things from the review are worth mentioning:

-   I asked whether the map could keep just the first global per indicator. It cannot. Globals get unregistered when a library is unloaded, and if the first one goes away the checker would not know whether others with the same indicator are still registered. So the map keeps the full list.

-   ASan used to keep its globals in a map. It was replaced with a list in 2011, when the runtime stopped using the STL.[^fn-stl] The sanitizer runtime has its own `DenseMap` these days, so the patch could bring a map back without bringing the STL with it.

# Results

The same hello world, built with the patched compiler-rt, starts in 97 milliseconds (the figure below). That is 59 times faster.

<figure class="asan-fig">
<div class="asan-bars" role="img" aria-label="Wall-clock time of the reproduction: 5.70 seconds before the patch, 97 milliseconds after it.">
<div class="row"><span>Before</span><i style="--value:100%"></i><b>5.70 s</b></div>
<div class="row"><span>After</span><i class="final" style="--value:1.7%"></i><b>0.097 s</b></div>
</div>
<figcaption>Wall-clock time of the hello world with five shared libraries and 265,000 globals, before and after the patch.</figcaption>
</figure>

On our production binaries the ODR check used to take seconds, in the worst cases more than ten. With the patch it is practically free, and `__asan_register_globals` no longer shows up prominently in profiles.

# Open questions

The patch fixes one pathological case. It left me with three questions that I do not have good answers to.

**Developers' perception.** "Sanitizers are too slow" is the most likely reaction to a ten-second start-up, and it is a reasonable one. Very few people will profile the ASan runtime before turning it off. Can the runtime provide better upper bounds on its own work, and can it tell the user when it is spending an unusual amount of time somewhere?

**Benchmarks.** How do we protect against regressions like this going forward? The runtime's tests check behaviour. As far as I know, nothing would have failed if registration had become ten times slower.

**ODR checker defaults.** The default setting reports same-size duplicates, which gives too many false positives on a large codebase. False negatives are possible too: the test I added with the patch records one, where unloading a library resets the indicator and a later, real violation goes unreported. What does "good" mean for the ODR checker?

Thanks to [Vitaly Buka](https://github.com/vitalybuka) for the review and for the context on the compiler-rt codebase.

## References and notes

[^fn-indicator]: This is the indicator-based checker, used when Clang instruments globals with `-fsanitize-address-use-odr-indicator`. There is an older, poisoning-based check as well. The patch does not touch it, and we do not use it.

[^fn-estimate]: The estimate is mine and depends on the order in which the globals are registered: 3,000 duplicates in each of four libraries, each walking a list that has grown by 53,000 nodes per library. The measured 5.7 seconds works out to between 2 and 3 nanoseconds per step.

[^fn-pr]: Artem Pianykh, "[\[asan\] Speed up ASan ODR indicator-based checking][pr]," llvm/llvm-project pull request #100923, July 2024.

[^fn-stl]: "[\[asan\] get rid of std::map][stl]," December 2011.

[video]: https://www.youtube.com/watch?v=S9943zeZN5c
[slides]: https://llvm.org/devmtg/2025-04/slides/lightning_talk/pianykh_quadratic.pdf
[repo]: https://github.com/artempyanykh/eurollvm25
[pr]: https://github.com/llvm/llvm-project/pull/100923
[stl]: https://github.com/llvm/llvm-project/commit/e4bada2c946e5399fc37bd67421de01c0047ad38

</div>
