---
title: "Writing a compiler in F#, part 1: term reduction by substitution"
category: compilers, fsharp
---

*This is the written companion to [part 1 of the video series](#the-video) in which I build a
compiler backend for Fang, a small **f**unctional l**ang**uage, in F#.*

In this part we define the language's abstract syntax tree and write the simplest interpreter that
can run it: about a hundred lines that evaluate a program by rewriting its syntax tree. It is slow,
but it is enough to compute Fibonacci numbers with nothing but lambdas, and to see the
difference between lazy and eager evaluation in one line of code.

<!--more-->

<div class="fang-series">
**Writing a compiler in F#**, a companion to the [video series](/posts/2022-09-12-writing-compiler-series.html):

<ol>
<li class="is-here">Term reduction by substitution</li>
<li><a href="/posts/2022-01-10-fang-2-environments-closures.html">Environments, closures, let-bindings</a></li>
<li><a href="/posts/2022-05-09-fang-3-bytecode-basics.html">Bytecode basics</a></li>
<li><a href="/posts/2022-05-14-fang-4-bytecode-let-bindings.html">Bytecode and let-bindings</a></li>
<li><a href="/posts/2022-09-12-fang-5-bytecode-finale.html">Bytecode finale</a></li>
</ol>
</div>

# Why, and the plan

I had a few days off before the New Year and wanted to do something new. Writing a compiler is
challenging and a good way to learn, and I had used neither F# nor .NET before. The .NET 6 SDK
runs on Windows, Linux and macOS, including natively on M1, so it was a good moment to try both.

A compiler usually has at least two parts. The *front end* parses source code, analyses it, and
produces an internal representation, for example an abstract syntax tree (AST). The *back end*
takes that representation and does one of three things with it:

<figure class="fig" id="fang-plan">
<div class="fig-body">
<div class="fang-plan">
<div class="stage is-skipped"><b>Front end</b><small>parsing, semantic analysis</small><em>skipped: ASTs are written by hand</em></div>
<div class="arrow">→</div>
<div class="stage"><b>AST</b><small>internal representation</small><em>this part</em></div>
<div class="arrow">→</div>
<div class="backends">
<div class="stage"><b>Interpreter</b><small>walk the tree and execute it</small><em>parts 1 and 2</em></div>
<div class="stage"><b>Bytecode</b><small>instructions for a virtual machine</small><em>parts 3 to 5</em></div>
<div class="stage is-skipped"><b>Native code</b><small>instructions for a real machine</small><em>not covered in the series</em></div>
</div>
</div>
</div>
<figcaption>The series is about the back end. Each part implements one complete way to run a Fang program.</figcaption>
</figure>

The series skips the front end and starts from an AST built by hand. The interpreter comes first
because it is the easiest back end to write, and it comes in two versions: a simple one that reduces
expressions by substitution (this part), and a faster one ([part 2](/posts/2022-01-10-fang-2-environments-closures.html)).
Bytecode follows.

# The language

Fang is a variation of the untyped λ-calculus, which has only three kinds of terms:

1. a *variable*, such as `x`;
2. a *lambda abstraction*, such as `λx. x + 1`: a function with a bound variable `x` and a body;
3. an *application* of one term to another, such as `(λx. x + 1) y`.

That is the whole calculus. There are no numbers and no arithmetic in it. Numbers, booleans and
operations on them can be encoded with lambdas alone (Church encoding), but the encoding is not
fun to work with. So Fang adds three things on top: integer literals, built-in arithmetic and
comparison, and a conditional.

```fsharp
type VarName = string

type BType = Int of int

type ArithmeticFn =
    | Add
    | Sub
    | Mul
    | Div

type ComparisonFn =
    | Less
    | Equal
    | Greater

type BuiltinFn =
    | Arithmetic of fn: ArithmeticFn * opA: Expr * opB: Expr
    | Comparison of fn: ComparisonFn * lhs: Expr * rhs: Expr

and Expr =
    | Var of VarName
    | Abs of var: VarName * body: Expr
    | App of expr: Expr * arg: Expr
    | Lit of BType
    | Builtin of BuiltinFn
    | Cond of pred: Expr * trueBranch: Expr * falseBranch: Expr
```

In F#, as in OCaml, a name must be defined before it is used. `BuiltinFn` and `Expr` refer to each
other, so no order of definitions works; the `and` keyword exists for exactly this case.

The first three cases of `Expr` are the λ-calculus. The last three are the additions.

With no parser, programs are values of type `Expr` written by hand. Here is the increment function
`λx. x + 1` and its application to a number:

```fsharp
let lit (n: int) = Lit(Int n)

let incrFn =
    Abs(var = "x", body = Builtin(Arithmetic(Add, Var "x", lit 1)))

let incrApp (n: int) = App(expr = incrFn, arg = lit n)
```

# Evaluation by term reduction

To evaluate an expression we need a function that takes an `Expr` and returns something. In this
part it returns another `Expr`: the input, reduced as far as it will go. Evaluating
`(λx. x + 1) 42` should give the literal `43`.

Since the language is untyped, some terms cannot be reduced to anything meaningful. Applying the
number `1` to a function is one example. We could encode the failure in the result type, but
malformed terms are the sad path, and exceptions keep the code focused on the interesting part:

```fsharp
type EvalError = WrongType of Expr * expectedType: string

exception EvalException of EvalError

let exprAsInt =
    function
    | Lit (Int i) -> i
    | other -> raise (EvalException(WrongType(other, "int")))

let exprAsAbs =
    function
    | Abs (var, body) -> var, body
    | other -> raise (EvalException(WrongType(other, "lambda")))
```

The evaluator is one recursive function with a case for each kind of expression:

```fsharp
let evalArithmetic fn a b =
    match fn with
    | Add -> a + b
    | Sub -> a - b
    | Mul -> a * b
    | Div -> a / b

let evalComparison fn l r =
    match fn with
    | Less -> if l < r then 1 else 0
    | Equal -> if l = r then 1 else 0
    | Greater -> if l > r then 1 else 0

let rec eval (expr: Expr) : Expr =
    match expr with
    | Lit _ -> expr
    | Builtin (Arithmetic (fn, opA, opB)) ->
        let a = eval opA |> exprAsInt
        let b = eval opB |> exprAsInt
        Lit(Int(evalArithmetic fn a b))
    | Builtin (Comparison (fn, lhs, rhs)) ->
        let l = eval lhs |> exprAsInt
        let r = eval rhs |> exprAsInt
        Lit(Int(evalComparison fn l r))
    | Cond (pred, t, f) ->
        if (eval pred |> exprAsInt) <> 0 then eval t else eval f
    | Abs _ -> expr
    | App (expr, arg) ->
        let lambdaVar, lambdaBody = eval expr |> exprAsAbs
        subst lambdaVar arg lambdaBody |> eval
    | Var _ -> expr
```

Case by case:

- **Literals** cannot be reduced any further, so they are returned as they are.
- **Built-ins** evaluate both operands, check that both came out as integer literals, and compute.
  There is no boolean type: a comparison returns `1` for true and `0` for false.
- **Conditionals** evaluate the predicate and then only the branch that was chosen. Zero is false,
  anything else is true.
- **Abstractions** are returned as they are. The alternative is to reduce the body first and return
  a simplified lambda. The two choices give different evaluation strategies; leaving the lambda
  alone is the simpler one.
- **Variables** that reach `eval` are free: no lambda binds them, so they have no value. We could
  raise an error here. For now the variable is returned unchanged.
- **Application** is where the work happens.

By default F# only warns when a `match` does not cover every case. I turned warning `FS0025` into
an error with a compiler flag, so that a forgotten case does not compile.

## Application is substitution

To apply `λx. x + 1` to `42`, take the body `x + 1` and replace every *free* occurrence of `x` in
it with `42`. An occurrence is free in the body if no lambda inside the body binds it again. That
gives `42 + 1`, which then has to be evaluated.

```fsharp
let rec subst (replaceWhat: VarName) (replaceFor: Expr) (expr: Expr) : Expr =
    let substFn = subst replaceWhat replaceFor

    match expr with
    | Lit _ -> expr
    | Builtin (Arithmetic (fn, opA, opB)) -> Builtin(Arithmetic(fn, substFn opA, substFn opB))
    | Builtin (Comparison (fn, lhs, rhs)) -> Builtin(Comparison(fn, substFn lhs, substFn rhs))
    | Cond (pred, t, f) -> Cond(substFn pred, substFn t, substFn f)
    | App (expr, arg) -> App(substFn expr, substFn arg)
    | Var boundName -> if boundName = replaceWhat then replaceFor else expr
    | Abs (boundName, body) ->
        if boundName = replaceWhat then
            expr
        else
            Abs(boundName, substFn body)
```

Most cases are mechanical: substitute in every sub-expression and rebuild the node. Two cases
matter. A variable with the name we are looking for is replaced. A lambda that binds the *same*
name is left alone, because every occurrence of that name inside it belongs to the inner lambda,
not to the one being applied.

My first version of the application case did the substitution and returned its result. Running
`(λx. x + 1) 42` printed an unevaluated `42 + 1`. The debugger showed that substitution was
correct; what was missing was the second step. The result of a substitution is a new expression,
and it has to be evaluated too:

<figure class="fig" id="fang-reduce">
<div class="fig-body">
<div class="fang-trace fig-mono">
<div class="step"><span>(λx. <b>x</b> + 1) 42</span><small>An application. Evaluate the function part: it is already a lambda.</small></div>
<div class="step"><span><b>42</b> + 1</span><small>Substitute <code>42</code> for the free <code>x</code> in the body. The first version stopped here.</small></div>
<div class="step"><span>43</span><small>Evaluate the result of the substitution. Both operands are literals, so add them.</small></div>
</div>
</div>
<figcaption>One application takes two steps: rewrite the body, then evaluate what the rewrite produced.</figcaption>
</figure>

A function of two arguments is a lambda that returns a lambda, applied twice. Subtraction as
`λx. λy. x - y`:

```fsharp
let subFn =
    Abs(var = "x", body = Abs(var = "y", body = Builtin(Arithmetic(Sub, Var "x", Var "y"))))

let subApp (x: int) (y: int) = App(App(subFn, lit x), lit y)
```

`eval (subApp 42 2)` gives `Lit (Int 40)`. Nested lambdas and nested applications work.

# Recursion without names

The real test is the Fibonacci function. Its usual definition is recursive:

```
fib n = if n < 2 then 1 else fib (n - 1) + fib (n - 2)
```

Fang has no way to bind a name to anything yet, let alone to bind it recursively. The λ-calculus
has a workaround called a *fixed-point combinator*. The best known one is Y:

```
Y = λf. (λx. f (x x)) (λx. f (x x))
```

I cannot say I have internalised this definition; I copied it. Its useful property is that
`Y g` reduces to `g (Y g)`. So if we write a function that takes "itself" as an extra first
argument, `Y` supplies that argument:

```fsharp
// Y = \f. (\x. f (x x)) (\x. f (x x))
let lazyFixpoint =
    let innerAbs =
        Abs(var = "x", body = App(expr = Var "f", arg = App(expr = Var "x", arg = Var "x")))

    Abs(var = "f", body = App(expr = innerAbs, arg = innerAbs))

// \f. \n. if n < 2 then 1 else f (n - 1) + f (n - 2)
let fibStep =
    let fibOf (k: int) =
        App(Var "f", Builtin(Arithmetic(Sub, Var "n", lit k)))

    Abs(
        var = "f",
        body =
            Abs(
                var = "n",
                body =
                    Cond(
                        pred = Builtin(Comparison(Less, Var "n", lit 2)),
                        trueBranch = lit 1,
                        falseBranch = Builtin(Arithmetic(Add, fibOf 1, fibOf 2))
                    )
            )
    )

let fib (n: int) = App(App(lazyFixpoint, fibStep), lit n)
```

Writing ASTs like this by hand is convoluted, and a front end would be nice to have. But it works:
`fib 1`, `fib 2` and `fib 3` evaluate to 1, 2 and 3.

## How fast is it?

Not very. In the video, `fib 26` took 1.7 seconds and `fib 30` took 12 seconds. Every application
rewrites a tree, and Fibonacci through a fixed-point combinator does a lot of applications. For a
naive evaluator of about a hundred lines I think that is not too bad.

# Lazy versus eager, in one line

Look at the application case again:

```fsharp
    | App (expr, arg) ->
        let lambdaVar, lambdaBody = eval expr |> exprAsAbs
        subst lambdaVar arg lambdaBody |> eval
```

The argument is substituted into the body *unevaluated*. It is evaluated later, and only if the
body needs it. This strategy is known as *call by name*, a form of lazy evaluation.

Evaluating the argument first is a one-line change:

```fsharp
        subst lambdaVar (eval arg) lambdaBody |> eval
```

Now the interpreter is *eager* (call by value), and `fib` no longer works: it dies with a stack
overflow on the first call. The cause is the `x x` inside Y:

<figure class="fig" id="fang-fix">
<div class="fig-body">
<div class="fang-trace fig-mono">
<div class="step"><span>(λx. f (x x)) (λx. f (x x))</span><small>The body of <code>Y</code>, after <code>f</code> has been supplied. Call the lambda <code>W</code>, so this is <code>W W</code>.</small></div>
<div class="step"><span><b>f (W W)</b></span><small><b>By name:</b> substitute and stop. The argument <code>W W</code> is left alone until <code>f</code> asks for it. At the bottom of the recursion, when <code>n &lt; 2</code>, it never does, and the unrolling stops.</small></div>
<div class="step"><span><s>f (f (f (f (… W W …))))</s></span><small><s>By value:</s> the argument <code>W W</code> must be evaluated before <code>f</code> is called. It reduces to <code>f (W W)</code>, whose argument must be evaluated first, and so on without end.</small></div>
</div>
</div>
<figcaption>The same term under the two strategies. Call by value keeps evaluating the self-application and never reaches <code>f</code>.</figcaption>
</figure>

An eager language needs a different combinator, sometimes called Z. It hides the self-application
behind one more lambda, so that evaluating the argument stops at that lambda:

```
Z = λf. (λx. f (λv. x x v)) (λx. f (λv. x x v))
```

```fsharp
let eagerFixpoint =
    let indirection =
        Abs(
            var = "v",
            body = App(expr = App(expr = Var "x", arg = Var "x"), arg = Var "v")
        )

    let innerAbs =
        Abs(var = "x", body = App(expr = Var "f", arg = indirection))

    Abs(var = "f", body = App(expr = innerAbs, arg = innerAbs))
```

With `eagerFixpoint` in place of `lazyFixpoint`, the eager interpreter computes Fibonacci numbers
again. In my runs it was a bit slower than the lazy one.

The point is how small the difference is. Lazy or eager is decided by where one call to `eval`
goes, and the fixed-point combinator has to match the choice.

# Where this leaves us

The interpreter can define functions, apply them, do arithmetic, make decisions, and even recurse
through a combinator. Its weakness is application: every call rewrites a syntax tree.
[Part 2](/posts/2022-01-10-fang-2-environments-closures.html) removes the rewriting by introducing
environments and closures, which makes the interpreter about ten times faster without making it
much more complicated. It also adds `let` bindings, so that recursive functions no longer need a
combinator.

The source code of Fang is [on GitHub](https://github.com/artempyanykh/Fang). The repository has
moved on since this part: it now has a parser, and the substitution interpreter survives only in
the history.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/qRHJ4qcFbNE" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

<style>
.fang-plan { display: grid; grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr) auto minmax(0, 1.3fr); gap: 1.2rem; align-items: center; }
.fang-plan .backends { display: grid; gap: 0.8rem; }
.fang-plan .arrow { color: var(--muted); font-size: 2rem; }
.fang-plan .stage { border: 0.1rem solid var(--ink); padding: 0.8rem 1rem; background: #fff; }
.fang-plan .stage b, .fang-plan .stage small, .fang-plan .stage em { display: block; }
.fang-plan .stage em { margin-top: 0.4rem; font-size: 1.3rem; color: var(--hl); font-style: normal; font-weight: 600; }
.fang-plan .stage.is-skipped { border-style: dashed; border-color: #999; color: var(--muted); }
.fang-plan .stage.is-skipped em { color: var(--muted); font-weight: 400; }
@media (max-width: 640px) {
  .fang-plan { grid-template-columns: minmax(0, 1fr); }
  .fang-plan .arrow { transform: rotate(90deg); justify-self: center; }
}
</style>
