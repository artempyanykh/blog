---
title: "Writing a compiler in F#, part 2: environments, closures, let-bindings"
category: compilers, fsharp
---

*This is the written companion to [part 2 of the video series](#the-video) in which I build a
compiler backend for Fang, a small functional language, in F#.*

The interpreter from [part 1](/posts/2021-12-28-fang-1-term-reduction.html) is simple but slow,
because every function call rewrites a syntax tree. In this part we stop rewriting trees. The
interpreter gets an *environment* and *closures*, the language gets `let` and `let rec`, and
`fib 30` goes from 17 seconds to 1.4 seconds in a debug build, with code that is in some ways
simpler than before.

<!--more-->

<div class="fang-series">
**Writing a compiler in F#**, a companion to the [video series](/posts/2022-09-12-writing-compiler-series.html):

<ol>
<li><a href="/posts/2021-12-28-fang-1-term-reduction.html">Term reduction by substitution</a></li>
<li class="is-here">Environments, closures, let-bindings</li>
<li><a href="/posts/2022-05-09-fang-3-bytecode-basics.html">Bytecode basics</a></li>
<li><a href="/posts/2022-05-14-fang-4-bytecode-let-bindings.html">Bytecode and let-bindings</a></li>
<li><a href="/posts/2022-09-12-fang-5-bytecode-finale.html">Bytecode finale</a></li>
</ol>
</div>

# The problem with substitution

Part 1 left us with an AST for a λ-calculus extended with integers, built-in operations and
conditionals, and an `eval` function that reduces an expression as far as it can. There is not
much to optimise in that code, except for one place: applying a lambda to an argument.

To evaluate `(λx. x + 1) 5`, the interpreter walks the body `x + 1`, builds a copy of it in which
every free `x` is replaced by the literal `5`, and then evaluates the copy. That is a tree rewrite
for every single call, and it is expensive.

The alternative is to leave the body alone and *write down somewhere* that, while this body is
being evaluated, `x` means `5`. That record is an **environment**: a mapping from names to values.
Evaluation consults it whenever it meets a variable.

<figure class="fig" id="fang-env-trace">
<div class="fig-body">
<div class="fang-trace fig-mono">
<div class="step"><span>(λx. x + 1) 5 <small>in</small> { }</span><small>Start with an empty environment.</small></div>
<div class="step"><span>x + 1 <small>in</small> { <b>x ↦ 5</b> }</span><small>Application: no rewriting. Add a mapping for the parameter and evaluate the body as it is.</small></div>
<div class="step"><span><b>5</b> + 1 <small>in</small> { x ↦ 5 }</span><small>Variable: look <code>x</code> up in the environment.</small></div>
<div class="step"><span>6</span><small>Both operands are integers, so add them.</small></div>
</div>
</div>
<figcaption>The same application as in part 1, evaluated with an environment. The syntax tree is never modified.</figcaption>
</figure>

# Values

This changes what `eval` means. In part 1 it took an expression and returned a reduced
expression. Now it takes an environment and an expression and returns a **value**. So we need a
type of values. Integers are the obvious case:

```fsharp
type Env = Map<VarName, Value>

and Value =
    | Int of int
    | Closure of Closure   // defined below
```

The cases for literals, arithmetic, comparison and conditionals change only mechanically: they
used to cast an `Expr` to an integer literal, and now they cast a `Value` to an `Int`. The
substitution function is deleted. The variable case finally does something:

```fsharp
    | Var var ->
        Env.lookupVar var env
        |> Option.defaultWith (fun () -> raise (EvalException(UnboundName var)))
```

(`Env` is a thin wrapper around F#'s immutable `Map`.) A name that is not in the environment is
an error. In part 1 a free variable was quietly returned
as it was.

# What is the value of a lambda?

We do not go inside a lambda's body to simplify it. But we cannot return the body alone either.
Consider a lambda inside a lambda, applied to one argument:

```
(λx. λy. x + y) 5
```

This is a partial application. The result is the function `λy. x + y`, *together with the fact
that `x` is `5`*. If we returned only `λy. x + y`, the binding for `x` would be lost by the time
somebody supplies `y`.

A piece of code packaged with the environment it needs is called a **closure**:

```fsharp
and Closure =
    { mutable env: Env
      var: VarName
      body: Expr }
```

(Why `env` is mutable will become clear in the section on recursive bindings.)

Evaluating a lambda captures the current environment:

```fsharp
    | Abs (var, body) -> Closure { env = env; var = var; body = body }
```

And applying a closure evaluates its body in the closure's *own* environment, extended with the
parameter:

```fsharp
    | App (expr, arg) ->
        let arg = eval env arg
        let closure = eval env expr |> valueAsClosure
        let appEnv = Env.add closure.var arg closure.env

        eval appEnv closure.body
```

<figure class="fig" id="fang-closure">
<div class="fig-body">
<div class="fang-closure-fig">
<div class="src fig-mono">(λx. λy. x + y) 5</div>
<div class="arrow">evaluates to</div>
<div class="closure">
<div class="title">Closure</div>
<div class="field"><small>var</small><span class="fig-mono">y</span></div>
<div class="field"><small>body</small><span class="fig-mono">x + y</span></div>
<div class="field is-env"><small>env</small><span class="fig-mono">{ x ↦ 5 }</span></div>
</div>
</div>
</div>
<figcaption>A closure is a lambda plus the environment that was current when the lambda was evaluated. Applying it to <code>3</code> evaluates <code>x + y</code> in { x ↦ 5, y ↦ 3 }.</figcaption>
</figure>

Note that the argument is evaluated before the call, so this interpreter is eager.

With that, the interpreter runs all the examples from part 1 when started with an empty
environment. The Fibonacci program, still written with a fixed-point combinator, took 17 seconds
for `fib 30` with the substitution interpreter as it stood at the end of part 1. With closures it
takes 3 seconds. A release build brings it down to 1.3 seconds.

# Let-bindings

Recall how part 1 defined Fibonacci: a `fibStep` function that receives itself as an argument,
and a fixed-point combinator to tie the knot. All of that only to let a function refer to itself
by name. It is cumbersome, and the language can do better with a new kind of node:

```fsharp
and Expr =
    // ...
    | Bind of recursive: bool * var: VarName * body: Expr * expr: Expr
```

A binding has a name, a body, and an expression in which the name is visible. For
`let x = 5 in x + 1`, the name is `x`, the body is `5`, and the expression is `x + 1`.

A non-recursive binding is easy. Evaluate the body, add a mapping from the name to that value,
and evaluate the expression in the extended environment.

## Recursive bindings

A recursive binding is harder:

```
let rec fib = λn. if n < 2 then 1 else fib (n - 1) + fib (n - 2) in fib 30
```

The body refers to `fib`. So to evaluate the body, the environment must already contain `fib`.
But the value of `fib` is the thing we are trying to compute. And once it is computed, it is a
closure whose captured environment must contain `fib`, mapped to that same closure. The
environment has to contain a value that contains the environment.

Two observations make this tractable.

First, not every recursive binding makes sense. In the Fibonacci example the name is used *under
a lambda*: evaluating the body creates a closure and does not need the value of `fib` yet. That
is a well-formed recursive binding. Compare it with `let rec x = 1 + x in x`, where evaluating the
body needs `x` immediately. That one is bad, and ideally we detect it.

Second, we can build the cycle in two steps if closures are mutable:

1. Bind the name to a dummy value, a **black hole**, and evaluate the body in that environment.
2. If the result is a closure, build the environment in which the name maps to the closure, and
   *patch* the closure so that its captured environment is that one.

```fsharp
and Value =
    | Int of int
    | Closure of Closure
    | BlackHole
```

```fsharp
    | Bind (recursive, var, body, expr) ->
        let bodyEnv =
            if recursive then
                Env.add var Value.BlackHole env
            else
                env

        let bodyVal =
            match eval bodyEnv body with
            | Closure c as v ->
                let closedEnv = Env.add var v env
                c.env <- closedEnv
                v
            | other -> other

        let exprEnv = Env.add var bodyVal env

        eval exprEnv expr
```

<figure class="fig" id="fang-knot">
<div class="fig-body">
<svg viewBox="0 0 600 190" role="img" aria-label="An environment maps fib to a closure, and the closure's captured environment points back to that same environment.">
<defs><marker id="knot-arrow" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0 0L10 5L0 10z" fill="#1a1a1a"/></marker>
<marker id="knot-arrow-hl" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0 0L10 5L0 10z" fill="#0b8a73"/></marker></defs>
<rect x="20" y="60" width="190" height="70" fill="#fff" stroke="#1a1a1a"/>
<text x="32" y="82" font-size="13" style="fill:#6b6b6b">Environment</text>
<text x="32" y="110" font-size="16" style="font-family:'Source Code Pro',monospace;white-space:pre">fib ↦</text>
<rect x="370" y="35" width="210" height="120" fill="#fff" stroke="#1a1a1a"/>
<text x="382" y="57" font-size="13" style="fill:#6b6b6b">Closure</text>
<text x="382" y="84" font-size="15" style="font-family:'Source Code Pro',monospace;white-space:pre">var   n</text>
<text x="382" y="108" font-size="15" style="font-family:'Source Code Pro',monospace;white-space:pre">body  if n &lt; 2 …</text>
<text x="382" y="132" font-size="15" style="font-family:'Source Code Pro',monospace;white-space:pre">env</text>
<path d="M92 105 H362" fill="none" stroke="#1a1a1a" stroke-width="1.5" marker-end="url(#knot-arrow)"/>
<path d="M420 136 V175 H115 V138" fill="none" stroke="#0b8a73" stroke-width="2" marker-end="url(#knot-arrow-hl)"/>
<text x="268" y="168" font-size="13" text-anchor="middle" style="fill:#0b8a73">patched after the body is evaluated</text>
<text x="290" y="97" font-size="13" text-anchor="middle" style="fill:#6b6b6b">black hole, then closure</text>
</svg>
</div>
<figcaption>Tying the knot. The closure is created while <code>fib</code> is still a black hole; then its environment is replaced by one in which <code>fib</code> is the closure itself.</figcaption>
</figure>

Now Fibonacci can be written directly, with no combinator:

```
let rec fib = λn. if n < 2 then 1 else fib (n - 1) + fib (n - 2) in fib 30
```

It gives the same answer and runs about 2.5 times faster than the fixed-point version on the
same interpreter, because one recursive call is now one application, not several.

## Catching bad recursive bindings

What happens with `let rec x = 1 + x in x`? The body looks up `x`, finds the black hole, and tries
to add `1` to it. The result is a type error: an integer was expected and a black hole was found.
That is correct but not helpful. A dedicated check in the variable case gives a specific error:

```fsharp
let checkBlackHole var =
    function
    | BlackHole -> raise (EvalException(InfiniteRecBinding var))
    | other -> other

    // in eval:
    | Var var ->
        Env.lookupVar var env
        |> Option.map (checkBlackHole var)
        |> Option.defaultWith (fun () -> raise (EvalException(UnboundName var)))
```

Now the program fails with a message that the name `x` was accessed before it had been evaluated.

# Numbers

All timings are for `fib 30` on my machine, as measured in the video.

<figure class="fig" id="fang-times-2">
<div class="fig-body">
<div class="fang-bars">
<div class="row"><span class="name">Substitution <small>fixed-point, debug build</small></span><span class="bar"><i style="width:82%"></i><em>17 s</em></span></div>
<div class="row"><span class="name">Closures <small>fixed-point, debug build</small></span><span class="bar"><i style="width:14.5%"></i><em>3 s</em></span></div>
<div class="row"><span class="name">Closures <small><code>let rec</code>, debug build</small></span><span class="bar"><i style="width:6.8%"></i><em>1.4 s</em></span></div>
<div class="row"><span class="name">Closures <small>fixed-point, release build</small></span><span class="bar"><i style="width:6.3%"></i><em>1.3 s</em></span></div>
<div class="row is-hl"><span class="name">Closures <small><code>let rec</code>, release build</small></span><span class="bar"><i style="width:3.4%"></i><em>0.7 s</em></span></div>
<div class="row"><span class="name">Haskell <small>GHCi, interactive mode</small></span><span class="bar"><i style="width:13%"></i><em>2.7 s</em></span></div>
<div class="row"><span class="name">Python</span><span class="bar"><i style="width:1%"></i><em>0.2 s</em></span></div>
</div>
</div>
<figcaption>Time to compute <code>fib 30</code>; shorter is better. The first five rows are Fang interpreters. From substitution to closures with <code>let rec</code> is more than a tenfold improvement in debug builds.</figcaption>
</figure>

For comparison I ran the same function in two other languages. Fang's interpreter was between
three and four times faster than GHC in interactive mode, which also used a lot of memory, and
about 3.5 times slower than Python. This is one benchmark, and it is probably not representative of
overall performance. Still, I did not expect a tree-walking interpreter this small to land there.

# Where this leaves us

The new interpreter is about ten times faster than the old one. The code is not much more
complicated, and without the substitution function it is in some ways simpler. The only
mind-bending part is the patching of closures for recursive bindings.

The two ideas introduced here, environments and closures, stay with us. In
[part 3](/posts/2022-05-09-fang-3-bytecode-basics.html) we start compiling Fang to bytecode and
write a virtual machine to run it, and the virtual machine will need both.

The source code of Fang is [on GitHub](https://github.com/artempyanykh/Fang); this interpreter
lives in `Core/TreeInterpreter.fs`.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/STzgckXYpjw" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

<style>
.fang-closure-fig { display: flex; flex-wrap: wrap; align-items: center; justify-content: center; gap: 1.6rem 2.4rem; }
.fang-closure-fig .arrow { color: var(--muted); font-style: italic; }
.fang-closure-fig .closure { border: 0.1rem solid var(--ink); background: #fff; min-width: 20rem; }
.fang-closure-fig .title { padding: 0.4rem 1rem; background: var(--ink); color: #fff; font-size: 1.2rem; font-weight: 600; letter-spacing: 0.08em; text-transform: uppercase; }
.fang-closure-fig .field { display: grid; grid-template-columns: 5rem 1fr; padding: 0.5rem 1rem; border-top: 0.1rem solid var(--rule); align-items: baseline; }
.fang-closure-fig .field.is-env { box-shadow: inset 0.4rem 0 0 var(--hl); }
</style>
