---
title: What a Functor is anyway?
category: category-theory
mathjax: on
---

<style>
.flower { display: grid; grid-template-columns: auto auto; justify-content: center; align-items: center; gap: 1rem 4rem; }
.flower svg { margin: 0; }
.fig .petal path, .fig .arr path { fill: none; stroke: currentColor; stroke-width: 1.6; }
.fig .petal polygon, .fig .arr polygon { fill: currentColor; stroke: none; }
.fig .petal, .fig .arr { color: var(--ink); transition: color 0.2s, opacity 0.2s; }
.fig .petal { cursor: pointer; }
.fig .petal text { font-size: 19px; font-style: italic; text-anchor: middle; fill: currentColor; }
.fig .petal.is-arg { color: var(--warn); }
.fig .petal.is-result path { stroke-width: 3.2; }
.fig .petal.is-result { color: var(--hl); }
.fig .petal.is-result text { font-weight: 700; }
.fig .obj { fill: var(--wash); stroke: var(--ink); stroke-width: 1.6; }
.fig .obj-label { font-size: 19px; font-style: italic; text-anchor: middle; }
.flower-side { display: grid; gap: 1.2rem; justify-items: center; }
.flower-table { border-collapse: collapse; font: 1.6rem "Droid Serif", Georgia, serif; font-variant-numeric: tabular-nums; width: auto; margin: 0; }
.flower-table th, .flower-table td { width: 3.6rem; height: 3.6rem; padding: 0; text-align: center; border: 0.1rem solid var(--rule); }
.flower-table th { font-style: italic; font-weight: 400; color: var(--muted); border: 0; }
.flower-table td { cursor: pointer; }
.flower-table td:hover { background: var(--wash); }
.flower-table td.is-on { background: var(--hl); color: #fff; font-weight: 700; }
.flower-readout { text-align: center; min-height: 4.4rem; }
.flower-readout b { font: italic 700 2rem "Droid Serif", Georgia, serif; }
.flower-readout b i, .flower-table th.op { font: 400 2.2rem "Source Sans Pro", sans-serif; }
#functor-fig text { font-size: 17px; font-style: italic; text-anchor: middle; }
#functor-fig .cat { font-size: 20px; font-style: normal; fill: var(--muted); }
#functor-fig .arr text { font-size: 15px; fill: currentColor; }
#functor-fig .arr.map path { stroke-dasharray: 5 4; }
#functor-fig .arr.map { color: var(--muted); }
#functor-fig .node, #functor-fig .arr { cursor: default; }
#functor-fig .is-dim { opacity: 0.25; }
#functor-fig .arr.is-on { color: var(--hl); }
#functor-fig .arr.is-on path { stroke-width: 2.8; }
#functor-fig .node.is-on text { fill: var(--hl); font-weight: 700; }
@media (max-width: 600px) {
  .flower { grid-template-columns: 1fr; justify-items: center; }
  .flower svg { width: 24rem; height: 24rem; }
}
</style>

**A functor is a homomorphism of categories.**
Nice and short definition, but it made absolutely no sense to me.
At the time I decided to step up my FP game, I was pretty well versed in Scalaz, confidently used Functor, Monad, Applicative and the like.
So, I jumped into a textbook on Category Theory... and got totally stuck.
Something just hadn't clicked in my mind, I couldn't map the math to Scalaz code, and instead of being enlightened I only got confused.
Then other things came up, and Cats were put on a back-burner.
The issue as I see it now was in the wrong mindset I developed while being exposed only to the code and internet articles.
Recently, I made another attempt in learning Category Theory which is on-going now and to some extent more successful.

<script src="/scripts/functor.js" defer></script>

<!--more-->

## What is a category?
It always helps to go back to basics when feeling confused.
So, let's start with the most basic thing in Cats, namely the definition of a category.

\def\dom{\mathsf{dom}\ }
\def\cod{\mathsf{cod}\ }
\def\id{\mathbb{1}}

Formally, a category $\mathscr{C}$ consists of:

1. A collection of objects $C_0 = \{A, B, C, \ldots\}$,
2. A collections of arrows[^morphisms] $C_1 = \{f, g, h, \ldots\}$.

Each arrow has a domain $\dom f = A \in C_0$ and a codomain $\cod f = B \in C_0$.
This is best visualized with an actual arrow going from $A$ to $B$, that is $A \xrightarrow{f} B$.

For each pair of arrows $f$ and $g$ such that $\cod f = \dom g$ there should exist another arrow $g \circ f$ called *a composition*.
This operation should be associative, that is
$$
(h \circ g) \circ f = h \circ (g \circ f).
$$

Another important piece in the definition of a category is the existence of an identity arrow.
Formally, for each object $A \in C_0$ there should be an arrow $\id_A: A \rightarrow A$ such that for every arrow $f: A \rightarrow B$ the following holds
$$
f \circ \id_A = \id_B \circ f = f.
$$

From a categorical point of view, objects are not that important, arrow and relationships between them are important.

So far, so good.
Let's make the last step and figure out what category we're dealing with as functional programmers. Apparently it has something to do with functions, and actually, that's pretty much it. Category $\mathscr{L}$[^lang] defined as follows:

* Objects $C_0$ are types of our programming language, like `Int`, `Float` or `Vector[String]`.
* Arrows $C_1$ are functions, e.g.

  ```
  def f(x: String): Int = x.length
  ```

* Composition $\circ$ is a regular function composition.

Not really a rocket science, but it takes time to sink in.

It helps to consider another example of a category.
I like to call it $\mathscr{F}lower$.
It consists of one artificial object $O$, and four arrows denoted as $0, 1, 2, 3$, with the composition being addition modulo 4.

<figure class="fig" id="flower-fig">
<div class="fig-body">
<div class="flower">
<svg viewBox="0 0 300 300" width="300" height="300" role="img" aria-label="The Flower category: one object O with four arrows 0, 1, 2 and 3, each looping from O back to O.">
<g class="petal" data-k="0"><path d="M139.5,131.8 C70.6,40.8 229.4,40.8 160.5,131.8"/><polygon points="160.5,131.8 162.7,122.2 169.2,127.1"/><text x="150.0" y="38.0">0</text></g>
<g class="petal" data-k="1"><path d="M168.2,139.5 C259.2,70.6 259.2,229.4 168.2,160.5"/><polygon points="168.2,160.5 177.8,162.7 172.9,169.2"/><text x="268.0" y="156.0">1</text></g>
<g class="petal" data-k="2"><path d="M160.5,168.2 C229.4,259.2 70.6,259.2 139.5,168.2"/><polygon points="139.5,168.2 137.3,177.8 130.8,172.9"/><text x="150.0" y="274.0">2</text></g>
<g class="petal" data-k="3"><path d="M131.8,160.5 C40.8,229.4 40.8,70.6 131.8,139.5"/><polygon points="131.8,139.5 122.2,137.3 127.1,130.8"/><text x="32.0" y="156.0">3</text></g>
<circle class="obj" cx="150" cy="150" r="19"/><text class="obj-label" x="150" y="156">O</text></svg>
</div>
</div>
<figcaption>The Flower category: one object and four arrows. Pick two arrows to compose them.</figcaption>
</figure>

A simple exercise for a reader would be to prove that:

1. the composition of arrows is associative,
2. arrow $0$ is an identity arrow.

Just by looking at $\mathscr{L}$ and $\mathscr{F}lower$ it is easy to see that the notion of a _category_ captures a very broad range of subjects.
We as functional programmers are interested in just one category, however, and that is $\mathscr{L}$.

## What is a functor?

In short, functor $F$ is a _structure preserving_ map from category $\mathscr{C} = \{C_0, C_1, \circ_\mathscr{C}\}$ to category $\mathscr{D} = \{D_0, D_1, \circ_\mathscr{D}\}$.
Since categories have objects **and** arrows we actually need two maps here:

* $F_0: C_0 \rightarrow D_0$ which maps objects to objects, and
* $F_1: C_1 \rightarrow D_1$ which maps arrows to arrows,

We also need laws that capture the essence of being a _structure preserving_ map:

1. Functor should preserve domain and codomain:
   $$
   \forall f: A \rightarrow B \in C_1 \implies F_1(f): F_0(A) \rightarrow F_0(B).
   $$
2. Functor should preserve composition:
   $$
   \forall f, g \in C_1, \cod f = \dom g: F_1 (g \circ_\mathscr{C} f) = F_1(g) \circ_\mathscr{D} F_1(f).
   $$
3. Functor should preserve identity arrow:
   $$
   \forall A \in C_0: F_1(\id_A) = \id_{F_0(A)}.
   $$

<figure class="fig fig-wide" id="functor-fig">
<div class="fig-body">
<svg viewBox="0 0 680 262" width="680" height="262" role="img" aria-label="A functor F maps the objects A, B and C of one category to F0(A), F0(B) and F0(C) in another, and the arrows f, g and their composition to F1(f), F1(g) and F1 of the composition, keeping the triangle's shape.">
<text class="cat" x="150" y="20">𝒞</text><text class="cat" x="520" y="20">𝒟</text>
<g class="node" data-k="A"><text x="60.0" y="211.0">A</text></g>
<g class="node" data-k="B"><text x="150.0" y="61.0">B</text></g>
<g class="node" data-k="C"><text x="240.0" y="211.0">C</text></g>
<g class="arr" data-k="f"><path d="M73.4,182.7 L134.6,80.7"/><polygon points="136.6,77.3 135.5,87.1 128.5,82.9"/><text x="88.0" y="122.0">f</text></g>
<g class="arr" data-k="g"><path d="M163.4,77.3 L224.6,179.3"/><polygon points="226.6,182.7 218.5,177.1 225.5,172.9"/><text x="212.0" y="122.0">g</text></g>
<g class="arr" data-k="gf"><path d="M86.0,205.0 L210.0,205.0"/><polygon points="214.0,205.0 205.0,209.1 205.0,200.9"/><text x="150.0" y="232.0">g <tspan style="font: 400 19px sans-serif">∘</tspan> f</text></g>
<g class="node" data-k="A"><text x="430.0" y="211.0">F₀(A)</text></g>
<g class="node" data-k="B"><text x="520.0" y="61.0">F₀(B)</text></g>
<g class="node" data-k="C"><text x="610.0" y="211.0">F₀(C)</text></g>
<g class="arr" data-k="f"><path d="M445.4,179.3 L502.5,84.2"/><polygon points="504.6,80.7 503.4,90.5 496.5,86.4"/><text x="448.0" y="122.0">F₁(f)</text></g>
<g class="arr" data-k="g"><path d="M535.4,80.7 L592.5,175.8"/><polygon points="594.6,179.3 586.5,173.6 593.4,169.5"/><text x="592.0" y="122.0">F₁(g)</text></g>
<g class="arr" data-k="gf"><path d="M474.0,205.0 L562.0,205.0"/><polygon points="566.0,205.0 557.0,209.1 557.0,200.9"/><text x="520.0" y="232.0">F₁(g <tspan style="font: 400 19px sans-serif">∘</tspan> f) = F₁(g) <tspan style="font: 400 19px sans-serif">∘</tspan> F₁(f)</text></g>
<g class="arr map" data-k="F"><path d="M272.0,130.0 L384.0,130.0"/><polygon points="388.0,130.0 379.0,134.1 379.0,126.0"/><text x="330.0" y="118.0">F</text></g>
</svg>
</div>
<figcaption>A functor maps objects to objects and arrows to arrows, and the picture keeps its shape: a composite arrow on the left lands on the composite of the images on the right. Point at an object or an arrow to see where it goes.</figcaption>
</figure>

This may seem abstract, but not crazy complicated, and it actually starts making sense if you give it enough thinking.

## How do we translate this into Scala?

First, we need to understand that the only category we're dealing with is $\mathscr{L}$.
So, every functor $F$ will be from $\mathscr{L}$ to $\mathscr{L}$.
Such functors are called _endofunctors_ [^endo].

Let's translate the definition from the previous section into Scala code.
There are two parts:

1. Mapping from any type to some other type. This is $F_0$ or "objects to objects".
2. Mapping from any function to some other function. This is $F_1$ or "arrows to arrows".

In the code that looks like this:

```scala
trait Functor {
  type F0[A]
  def F1[A, B](arrow: A => B): F0[A] => F0[B]
}
```

One specific example of a functor would be the following:

```scala
class ListFunctor extends Functor {
  type F0[A] = List[A]
  def F1[A, B](arrow: A => B): F0[A] => F0[B] = fa => fa.map(arrow)
}
```

It's relatively easy to check that functor laws hold for this object.

Consider another example:

```scala
class NotListFunctor extends Functor {
  type F0[A] = List[A]
  def F1[A, B](arrow: A => B): F0[A] => F0[B] = fa => List.empty[B]
}
```

We have all necessary pieces defined, but the resulting object is not a functor because some of the laws don't hold.
Give it a minute and think which law doesn't hold here.

Sometimes when there is a functor defined with `type F0[A] = F[A]`, people say that `F` is a functor.
This is confusing and not true.
`F[_]` is just a type constructor or, in other words, a mapping from any type `A` to some other type.
A functor is a thing on its own, and specific `F` is just a part of its definition.

An interesting question is whether there is a single functor with `type F0[A] = List[A]`.
The answer is _yes_, and it actually holds true for pretty much every parametric data type.
Fascinating!

One very different example of a functor would be the following:

```scala
class IntFunctor extends Functor {
  type F0[A] = Int
  def F1[A, B](f: A => B): F0[A] => F0[B] = x => x
}
```

We don't have a parametric data type here.
Instead, we map every type to `Int`.
It's a good exercise to show that this actually is a functor.

Enough with examples.
Let's compare the definition of a functor above with a simplified version in Scalaz:

```scala
trait ScalazFunctor[F[_]] {
  def map[A, B](fa: F[A])(f: A => B): F[B]
}
```

It's close, but not exactly the same.
I think that we end up with `ScalazFunctor` instead of `Functor` for a couple reasons.
First, if you want to use a functor as an implicit parameter in a function, it's more convenient to have `F0` as a type parameter of a `Functor`.
After fixing that we have:

```scala
trait Functor[F0[_]] {
  def F1[A, B](arrow: A => B): F0[A] => F0[B]
}
```

Next issue is with type inference --- we need to specify type arguments on every `F1` invocation.
If we make `F0[A]` the first argument to `F1[A, B]` then the compiler will usually figure out `A` and `B` on its own.
After this change we arrive at:

```scala
trait Functor[F0[_]] {
  def F1[A, B](f0a: F0[A])(arrow: A => B): F0[B]
}
```

This perfectly matches `ScalazFunctor`, the definitions are completely equivalent and `ScalazFunctor` is actually more convenient to use.
The downside of the latter definition, in my opinion, is that it hides _objects to objects_ part of a functor definition, and makes relating math and code harder.

## Conclusion
At this point, I'm pretty happy with my understanding of basic categorical notions and how to map them to the code.
There are a couple more things that require a deeper dive in, for instance, the notion of _structure preserving_ actually has a precise definition, although it was used rather loosely in this post.
Also, the proof of uniqueness of `ListFunctor` and other similar functors is still an open question to me.

---
---

[^morphisms]: Arrows are also called morphisms.
[^lang]: $\mathscr{L}$ from "**L**anguage". I'm deliberately avoiding possible complications related to the presence of side-effects and such.
[^endo]: _Endo_ stands for "internal/within".
