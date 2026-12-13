---
title: What's new in Scala 3
category: scala, convo
---

This is a two-part conversation with Anton Sviridov (at the time a Staff Engineer @ Disney
Streaming) about new features and quality of life improvements in Scala 3. Anton had
been writing nothing but Scala for the previous three years, and I had been away from the
language. He drove the editor, and I asked questions.

Part 1 covers the "standalone" features: `@main`, enums, opaque types, union types, strict
equality and optional braces. To be honest, this was already enough to get me excited about the
language again. Part 2 is about implicits, which were overhauled in Scala 3: several jobs that one
keyword used to do are now separate language features.

<!--more-->

This post is the written version of both videos. A few things to know before reading:

- We recorded in December 2020 and February 2021, on pre-release builds (3.0.0-M3 for part 1).
  Scala 3.0 came out later in 2021, and a few details changed on the way.
- The code below is not copied from the screen. I rewrote the examples to match what we discussed,
  using the syntax of the released language, and compiled them with Scala 3.3.
- Where an opinion is clearly Anton's, I say so. Elsewhere "we" means the two of us talking it
  through.

Anton also wrote [his own post](https://blog.indoorvivants.com/2020-12-30-scala3-video-part-I.html)
about part 1.

# Part 1: all the "small" things

## Getting started

Anton works on user services for Disney+, where a large part of the back end is Scala. There was no
plan to jump straight to Scala 3. The code bases were spread across 2.11, 2.12 and 2.13, and the
plan was to bring everything to 2.13 first, because the step from 2.13 to 3 is much less scary
than from 2.11.

The tooling is the tooling you know from Scala 2: sbt, Metals, Bloop. At the time of recording, an
sbt project needed the Scala version in `build.sbt` and one extra plugin. That was all.

## Top-level `@main`

Feature: [main methods](https://dotty.epfl.ch/docs/reference/changed-features/main-functions.html).

In Scala 2 an entry point is an object with a `main` method, or an object that extends `App`:

```scala
// Scala 2
object Hello {
  def main(args: Array[String]): Unit =
    println(s"Hello, ${args(0)}")
}
```

In Scala 3 any method can be an entry point, and it does not have to live inside an object:

```scala
// Scala 3
@main def hello(name: String, times: Int) =
  for _ <- 1 to times do println(s"Hello, $name")
```

The compiler generates a class named `hello` with a real `main` method that the JVM recognises.
It also does rudimentary parsing of command line arguments: the parameters of the method are the
arguments of the program. Run it with one argument too few and it stops with "more arguments
expected".

Anton's guess was that the annotation follows the success of Ammonite, the Scala scripting
environment, which uses an annotation of the same name. It does not handle options, so it does
not replace a command line parsing library. But for scripts and small tools it means less code to
write and fewer opportunities for bugs.

## Enums

Feature: [enums](https://dotty.epfl.ch/docs/reference/enums/enums.html).

A simple enumeration in Scala 2 is a sealed trait with case objects:

```scala
// Scala 2
sealed trait Color
object Color {
  case object Red   extends Color
  case object Green extends Color
  case object Blue  extends Color
}
```

Scala 3 has a keyword for it:

```scala
// Scala 3
enum Color:
  case Red, Green, Blue
```

It is not only for constants. Cases can carry data, which makes `enum` a short way to write the
sealed hierarchies that Scala 2 code is full of. The compiler generates the sealed parent, the
companion object, and everything that case classes give you. Pattern matching on an enum is
checked for exhaustiveness.

```scala
enum Paint:
  case Red(intensity: Double)
  case Green(emerald: Boolean)
  case Blue
```

Enums can have type parameters and methods. Type parameters declared on the enum are visible in
all of its cases, and `this` refers to the current value:

```scala
enum Tree[T]:
  case Leaf(value: T)
  case Node(subtrees: Vector[Tree[T]])

  def map[X](f: T => X): Tree[X] = this match
    case Leaf(value)    => Leaf(f(value))
    case Node(subtrees) => Node(subtrees.map(_.map(f)))
```

Is it only syntactic sugar? For the most part it generates what you would have written by hand.
For people who already use libraries such as enumeratum it is not a revolution. For everybody
else it removes a lot of boilerplate. Anton's broader point was that many Scala 3 features are
like this: things that libraries proved to be useful over the years, now given a canonical
implementation in the compiler.

## Opaque types

Feature: [opaque types](https://dotty.epfl.ch/docs/reference/other-new-features/opaques.html).

The problem is the *newtype* pattern. A term id, a document id and a number of occurrences are all
integers at run time, and that is the most efficient representation. At compile time we want
three different types, so that the compiler complains when a document id is used as a term id.
User ids, card ids, passwords and plain strings are the same story.

In Scala 2 the standard tool is a value class:

```scala
// Scala 2
case class TermId(underlying: Int) extends AnyVal
```

The promise is that `TermId` is erased to an `Int`. We looked at the bytecode, and for a single
value passed to a function the promise holds: only primitives, no allocation. Then we put the
values in a `List[TermId]`, and there it was: the bytecode allocates `TermId` objects. A value
class can still override `equals` and `hashCode`, and it can be used as a generic type argument.
To support that, the compiler has to box it. When exactly this happens is hard to predict.

Opaque types solve this:

```scala
// Scala 3
object TermIndex:
  opaque type TermId = Int
  opaque type DocumentId = Int
  opaque type Occurrences = Int

  object Occurrences:
    def safe(i: Int): Option[Occurrences] = Option(i).filter(_ > 0)

  extension (t: TermId) def toInt: Int = t

  // Inside TermIndex the aliases are transparent: these are plain Ints.
  val data: Map[TermId, Vector[(DocumentId, Occurrences)]] =
    Map(0 -> Vector((1, 25), (2, 42)))
```

An opaque type is a type alias with a boundary:

- **Inside** the scope where it is defined (here, the object `TermIndex`) it is an ordinary
  alias. A `TermId` *is* an `Int`. You can add a term id to a document id if you want to.
- **Outside**, nothing is known about it. An `Int` is not a `TermId`, and there is no way to make
  one unless the defining scope offers a constructor, such as `Occurrences.safe` above. Methods
  are added with extension methods, since there is no class body to put them in.

In the bytecode there is no `Occurrences` class at all. `Option[Occurrences]` still boxes the
integer into a `java.lang.Integer`, as any generic container on the JVM must, but the extra
wrapper object is gone.

I pointed out that the smart constructor is not enforced inside the scope: the `data` map above is
built from raw integers and skips the check. That is by design. The defining scope is the one
unsafe place, and everything outside it is tightly controlled.

The same boundary applies to implicits. An instance of a type class for `Int` is not
automatically an instance for `TermId` outside the scope. Inside, where the alias is visible, one
line reuses it:

```scala
  // inside object TermIndex
  given Show[TermId] = showInt   // showInt is the Show[Int] instance
```

It is a lovely feature. There is no wrapping and unwrapping, and no allocation.

## Union types

Feature: [union types](https://dotty.epfl.ch/docs/reference/new-types/union-types.html).

A union type `A | B` is the type of values that are either an `A` or a `B`, with no wrapper
around them. Combined with singleton types (which Scala has had since 2.13) it can describe a
closed set of literals:

```scala
type Answer = "yes" | "no"

val answer: Answer = "yes"
// val maybe: Answer = "maybe"   // does not compile
```

For some reason this felt like magic to me. TypeScript users will recognise it.

Two things to know. First, union types exist only at compile time. We could not find any class
for the union in the bytecode. Second, the compiler does not infer a union unless you ask for
one. Without the annotation, `val answer = "yes"` is a `String`.

The use I was most curious about is error handling. Suppose two services fail with unrelated
error types. In Scala 2 you either fold all errors into one hierarchy or wrap them in something
and inspect it at run time. Neither is ideal. With unions:

```scala
enum Error1:
  case NotFound, Timeout
enum Error2:
  case Denied

def service1: Either[Error1, String] = Left(Error1.Timeout)
def service2: Either[Error2, String] = Right("ok")

val program: Either[Error1 | Error2, String] =
  for
    a <- service1
    b <- service2
  yield a + b

def describe = program match
  case Right(value)          => value
  case Left(Error1.NotFound) => "not found"
  case Left(Error1.Timeout)  => "timeout"
  case Left(Error2.Denied)   => "denied"
```

Without the type annotation on `program`, the error type is inferred as a useless common
supertype. With it, the for-comprehension type-checks, and the `match` is checked for
exhaustiveness across both enums: remove a case and the compiler lists what is missing. Once one
signature mentions the union, it propagates. Combining `program` with another program that fails
only with `Error1` infers the union with no further annotations.

Anton was more reserved than I was. He distinguishes handling *errors*, such as exceptions that
can be thrown from anywhere and are not represented in either enum, from handling *invalid
states* returned by a service. For invalid states he said this looked quite good, better than he
had expected. For full-scale error handling, the typed error channel hides the fact that other
things can still go wrong.

He also raised a general caution. Existing libraries had been built against every compiler
build for a long time, so the old features were well tested. The new features had not had that
testing yet. We even hit something that looked like a bug while writing a union with a repeated
member. It was a milestone build, so that is what you would expect.

## Strict equality

Feature: [multiversal equality](https://dotty.epfl.ch/docs/reference/contextual/multiversal-equality.html).

In Scala `==` delegates to Java's `equals`, whose contract is that any object can be compared
with any other object. So this compiles, and is always false:

```scala
"hello" == 25
```

Usually that is not what you want. It bites during refactoring. Anton's example was a function
that used to return a string and was changed to return an integer, while a test went on comparing
its result with a string. The comparison could never be true again, the assertion kept passing,
and the compiler said nothing.

Scala 3 has an opt-in mode in which `==` and `!=` require evidence that the two types can be
compared. The evidence is an instance of the type class `CanEqual`:

```scala
import scala.language.strictEquality

class Foo(val x: Int)
case class Bar(x: Long) derives CanEqual

Bar(1) == Bar(1)   // compiles
Foo(5) == Foo(5)   // error: Values of types Foo and Foo cannot be compared with == or !=
```

The evidence can be derived with a `derives` clause, or supplied separately:

```scala
given CanEqual[Foo, Foo] = CanEqual.derived
```

`CanEqual` only gives *permission* to compare. The comparison itself is still done by `equals`.
For a plain class that means reference equality, unless you override `equals` yourself.

What surprised me is that under this flag even a case class cannot be compared with itself
until it derives `CanEqual`. Case classes exist so that the compiler generates structural
equality for them. Requiring a `derives` clause on each one means a mechanical change all over an
existing code base. That felt too conservative to me, and I said so.

Anton's reading was that the rollout is deliberately cautious. There are far fewer case class
*definitions* than there are comparisons, so annotating definitions is the small change. The big
one would be making the standard library demand the evidence, for example in `List.contains`.
Generic case classes may also make an automatic rule harder. We agreed that neither of us knew
the real reason.

The mode can be turned on for a whole build with a compiler flag, or for one file with the
import above, so it can be adopted gradually.

## Optional braces

Feature: [optional braces](https://dotty.epfl.ch/docs/reference/other-new-features/indentation.html).

This was the most controversial feature by far. In Scala 3 indentation is significant by default
and braces are optional:

```scala
// Scala 2
trait Greeter {
  def greet(s: String): String = {
    s match {
      case "hello" => "hi"
      case other =>
        if (other.isEmpty) "?" else other
    }
  }
}
```

```scala
// Scala 3
trait Greeter:
  def greet(s: String): String =
    s match
      case "hello" => "hi"
      case other =>
        if other.isEmpty then "?"
        else other
  end greet
end Greeter
```

The parentheses around conditions are optional too (`if … then`). To me it looks a lot like
OCaml.

The arguments in favour: less clutter, and less variation between code bases. Scala 2 lets you
indent however you like, and switching a formatter on late in a project's life can change a huge
number of lines in one go. In Scala 3 wrong indentation is a compile error.

The argument against is refactoring. With braces, any well-formed snippet can be pasted anywhere.
With indentation, pasting takes more care, especially from Stack Overflow, Markdown or Slack.
It is a real problem in Python. We expect it to be milder in Scala, because the language is statically typed and a wrongly indented block will most
likely fail to compile, where in Python it may run and do something else.

I added a caveat from Haskell. A compile error is better than a run-time error, but it can be
misleading. I once lost a good while to a strange type error in generic monadic code before
realising the cause was indentation.

One specific hazard: Scala 3 allows definitions at the top level of a file. A method at the end
of a long trait, indented one step too little, silently becomes a top-level method. The optional
`end` markers shown above exist for this: they state where a long block finishes. (They gave me
Pascal flashbacks.)

Braces still work, the two styles can be mixed, and the compiler can rewrite code from one to the
other. Anton's view was that it is not nearly as big a deal as the arguments on the internet make
it seem, but a team needs to pick one style and stick to it.

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/GCuskYmhvAc" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

# Part 2: implicits

In Part 2 we dive deep into implicits, which have undergone a major overhaul in Scala 3. We
discuss a set of new language features tailored to cover the most common and idiomatic uses of
implicits.

## One keyword, four jobs

Anton considers Scala a fairly minimal language, with `implicit` as the thing that stands out.
In Scala 2 that single keyword does at least four different jobs:

```scala
// Scala 2

// 1. Extension methods: an implicit class.
implicit final class IntOps(private val value: Int) extends AnyVal {
  def squared: Int = value * value
}

// 2. Implicit conversion: an implicit method with an ordinary parameter.
implicit def intToString(i: Int): String = s"hello $i"

// 3. Type class instance: an implicit value.
implicit val intThing: MyThing[Int] = new MyThing[Int] {}

// 4. Type class derivation: an implicit method with an implicit parameter.
implicit def listThing[A](implicit a: MyThing[A]): MyThing[List[A]] =
  new MyThing[List[A]] {}
```

Each has its pitfalls. The formula for extension methods has to be memorised, and nothing tells
you to add `extends AnyVal`. Anton admitted that it took him an embarrassing number of years to
remember it. An implicit class is the same mechanism as an ordinary class plus an implicit
conversion to it, and we checked that either one enables `25.squared`.

The subtle part is the difference between jobs 2 and 4. Both are `implicit def`. One converts a
value of one type into another type behind your back. The other says "if there is an instance for
`A`, there is an instance for `List[A]`", which is how libraries build JSON codecs for nested
types. The only syntactic difference is whether the parameter is itself marked `implicit`.

On implicit conversions Anton was blunt: in his entire career he has not seen one in a code
base that did not lead to a problem.

Scala 3 gives each job its own syntax:

<figure class="fig" id="scala3-map">
<div class="fig-body">
<table class="scala3-map">
<thead><tr><th>Job</th><th>Scala 2</th><th>Scala 3</th></tr></thead>
<tbody>
<tr><td>Pass a value along implicitly</td><td><code>(implicit ctx: Ctx)</code></td><td><code>(using ctx: Ctx)</code></td></tr>
<tr><td>Provide such a value, or a type class instance</td><td><code>implicit val</code>, <code>implicit object</code></td><td><code>given</code></td></tr>
<tr><td>Derive an instance from other instances</td><td><code>implicit def f(implicit …)</code></td><td><code>given</code> with a <code>using</code> clause</td></tr>
<tr><td>Ask for the instance in scope</td><td><code>implicitly[T]</code></td><td><code>summon[T]</code></td></tr>
<tr><td>Add methods to an existing type</td><td><code>implicit class</code></td><td><code>extension</code></td></tr>
<tr><td>Convert one type into another</td><td><code>implicit def f(a: A): B</code></td><td><code>given Conversion[A, B]</code></td></tr>
<tr><td>A function that takes its argument implicitly</td><td><code>{ implicit ctx => … }</code></td><td>context function type <code>Ctx ?=> T</code></td></tr>
</tbody>
</table>
</div>
<figcaption>What the one keyword <code>implicit</code> did in Scala 2, and the separate construct for each job in Scala 3.</figcaption>
</figure>

The old `implicit` syntax keeps working. That is deliberate: the priority for Scala 3 was that
existing code can move to the new compiler first and adopt new syntax later, to avoid repeating
the Python 2 to Python 3 story.

## `using` and `given`

Features:
[using clauses](https://docs.scala-lang.org/scala3/reference/contextual/using-clauses.html) and
[given instances](https://docs.scala-lang.org/scala3/reference/contextual/givens.html).

`using` marks a parameter that the compiler fills in. `given` defines a value that it may use to
do so:

```scala
class Logger:
  def message(level: String, text: String): Unit = println(s"[$level] $text")

def f1(using logger: Logger): Unit = logger.message("info", "f1")
def f2(using logger: Logger): Unit = logger.message("info", "f2")

def test(using Logger): Unit =
  f1
  f2

given Logger = Logger()
```

Note that `test` does not name its parameter. It never touches the logger; it only passes it on.
Anton's way to read `(using Logger)` is as a statement about scope: inside this function it is
valid to call things that need a `Logger`.

His favourite illustration is from Scala Native. Functions that allocate memory take an implicit
`Zone`. A zone records every allocation made while it is open, and frees them all when its block
ends. So a function that requires a zone is saying "I may only be called where allocation is
safe", and it never has to free anything itself. It is the same idea as a memory arena.

Givens must have an explicit type, which Anton found ironic for something called implicit. The
compiler enforces it, and it is a good thing: an implicit whose type is inferred changes meaning
when its implementation changes.

For type classes, the instance is written with `given … with`:

```scala
trait Show[A]:
  def show(a: A): String

object Show:
  def apply[A](using s: Show[A]): Show[A] = s

  given Show[String] with
    def show(a: String) = a

  given Show[Int] with
    def show(a: Int) = a.toString
```

Instances do not need names. Placed in the companion object of the type class, they are found at
every call site without an import, which makes them look like global instances.

They are not global in Haskell's sense, though. Scala has no type class coherence: a given in a
nearer scope silently overrides the one in the companion. So some convention within a project is
still needed.

Context bounds (`[A: Show]`) work as before, and `summon` replaces `implicitly`.

## Extension methods

Feature: [extension methods](https://docs.scala-lang.org/scala3/reference/contextual/extension-methods.html).

Extension methods are now a language construct with a keyword of their own:

```scala
extension [A](a: A)(using s: Show[A])
  def shown: String = s.show(a)

def info[A: Show](a: A)(using logger: Logger): Unit =
  logger.message("info", a.shown)
```

The extension is declared for any `A` that has a `Show` instance. `extension` is a *soft*
keyword, so it can still be used as an ordinary identifier.

We looked at what this compiles to. For a top-level extension like this one, the bytecode
contains a static method on the synthetic object that holds the file's top-level definitions. It
takes the value and the `Show` instance as ordinary arguments and calls `show`. No wrapper class
is created and no conversion happens, which is more straightforward than what Scala 2 does.

There are three places to put an extension:

1. **Inside the type class trait.** It then needs no import. This is where we hit the confusing
   part. An extension method named `show` inside `trait Show`, next to the abstract `show(a: A)`,
   fails with a "double definition" error, because both compile to a method with the same
   signature. The compiler suggests the `@targetName` annotation. We could not get it to work
   during the recording and gave the extension a different name.
2. **At the top level or in an object.** There is no clash, but users have to import it. That is
   not necessarily bad: syntax imports put a lot of methods into scope, and it is useful to
   control that.
3. **In a trait that an object extends**, or a trait made available as a given. It works, but
   brings back an actual class and an instance of it.

## Implicit conversions

Implicit conversions are still possible. They are now instances of a class called `Conversion`:

```scala
object Dangerous:
  given intToString: Conversion[Int, String] with
    def apply(i: Int): String = s"hello $i"

def testMe(s: String): Boolean = s.contains("hello")
```

This is more explicit, both for the reader and for the compiler. Using a conversion without
`import scala.language.implicitConversions` produces a warning, which can be turned into an
error.

One finding surprised us both. With an old-style `implicit def` and a new `given Conversion`
for the same pair of types in scope, the compiler did not report an ambiguity. It quietly picked
the `Conversion`. For something as dangerous as conversions I would rather have an error.

## Importing givens

The part I liked most is that givens are imported separately from everything else:

```scala
import Dangerous.*                                // ordinary members only, no givens
import Dangerous.given                            // all givens
import Dangerous.intToString                      // one given, by name
import Dangerous.{given Conversion[Int, String]}  // one given, by type
```

(At the time of recording the wildcard was still written `_`.)

A wildcard import does not bring givens into scope. With only the first import, `testMe(25)` does
not compile, and the error message suggests the import that would fix it. So the imports at the
top of a file show whether anything implicit is coming in.

Importing by type fits how implicits work, since they are looked up by type. It may also help
compile times in implicit-heavy code, because less is in scope for the compiler to search. And it
may make the careful layering of implicits in libraries such as Cats less necessary.

For compatibility, an old-style `implicit def` *is* still imported by a wildcard, as it would be
in Scala 2. Only definitions written with `given` get the new behaviour.

## Context functions

Feature: [context functions](https://docs.scala-lang.org/scala3/reference/contextual/context-functions.html).

In Scala 2 a block can receive its argument implicitly: `withContext { implicit ctx => … }`. But
the type of that block is an ordinary function type, so the signature says nothing about
implicits, and every caller has to write `implicit ctx =>`.

Scala 3 has a type for it. `A ?=> B` is a function from `A` to `B` whose argument is passed
implicitly:

```scala
class LogContext

type WithLogging = LogContext ?=> Unit

def verify(using LogContext): Unit = ()

def withLogContext(body: WithLogging): Unit = body(using LogContext())

def myTest = withLogContext {
  verify
  verify
}
```

Inside the block a `LogContext` is available, and the caller does not write anything to get it.

This is a good base for DSLs. Anton's view is that DSLs are beautiful when they work and that one
must exercise restraint. Then we got carried away on purpose and sketched a testing DSL whose
*structure* is enforced by types alone:

```scala
import scala.util.NotGiven
import scala.annotation.implicitNotFound

class GroupContext
class TestContext

def group(name: String)(body: GroupContext ?=> Unit): Unit =
  body(using GroupContext())

def testCase(name: String)(body: TestContext ?=> Unit)(using GroupContext): Unit =
  body(using TestContext())

def assertion(name: String, cond: Boolean)(using TestContext): Unit = ()

@implicitNotFound("beforeAll can only be used directly inside a group, not inside a test case")
type OutsideTest = NotGiven[TestContext]

def beforeAll(setup: => Unit)(using GroupContext, OutsideTest): Unit = setup

def spec = group("rocket") {
  beforeAll { println("set the rocket up") }
  testCase("case 1") {
    assertion("25 should be positive", 25 > 0)
  }
}
```

The rules are in the signatures:

- `testCase` requires a `GroupContext`, so a test case can only appear inside a group.
- `assertion` requires a `TestContext`, so an assertion can only appear inside a test case.
  Written directly in a group, it fails with "No given instance of type TestContext was found".
- `beforeAll` must be in a group but *not* in a test case. A group's context is visible in
  everything nested in it, so requiring `GroupContext` is not enough. `NotGiven[T]` is evidence
  that succeeds only when there is *no* given of type `T`.

The default error for a failed `NotGiven` is a double negation that is hard to read, so the
example attaches a custom message with `@implicitNotFound`. Anton called this the single nicest
thing a library author can do for users. (In the recording we put the annotation on the
parameter and lost some time because the message constant was not `final`, which the compiler
silently ignored. The type alias above is my simplification.)

## Better errors for missing instances

The last five minutes were worth it. Take a type class with an instance for `Int` and a rule
that lifts an instance for `A` to an instance for `List[A]`:

```scala
trait Divisible[A]:
  def divide(a: A, b: A): A

object Divisible:
  given Divisible[Int] with
    def divide(a: Int, b: Int) = a / b

  given listDivisible[A](using d: Divisible[A]): Divisible[List[A]] with
    def divide(as: List[A], bs: List[A]) = as.zip(bs).map((a, b) => d.divide(a, b))
```

`summon[Divisible[List[Int]]]` works. Ask for `Divisible[List[List[String]]]`, for which the
innermost instance is missing, and the compiler replies:

```
No given instance of type Divisible[List[List[String]]] was found for parameter x of method summon in object Predef.
I found:

    Divisible.listDivisible[List[String]](
      Divisible.listDivisible[String](/* missing */summon[Divisible[String]]))

But no implicit values were found that match type Divisible[String].
```

It shows the chain of derivation it built, and the exact place where the chain broke. Scala 2
would only say that the outermost implicit was not found. Understanding the inductive nature of
implicits is the hard part for beginners, and this error message teaches it.

We left type class derivation and metaprogramming for another conversation.

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/TdwkzNq2gY0" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

---

Getting started with Scala 3: [link to docs](https://dotty.epfl.ch/#getting-started).
Anton's script for dumping bytecode, which we used in both videos:
[link to GitHub Gist](https://gist.github.com/keynmol/c3ceb91c08c50f0b6c56068514c2021a).

<style>
.scala3-map { width: 100%; border-collapse: collapse; font-size: 1.45rem; }
.scala3-map th, .scala3-map td { text-align: left; vertical-align: top; padding: 0.6rem 0.8rem; border-bottom: 0.1rem solid var(--rule); }
.scala3-map th { font-size: 1.2rem; font-weight: 600; letter-spacing: 0.08em; text-transform: uppercase; border-bottom: 0.1rem solid var(--ink); }
.scala3-map td:first-child { width: 34%; }
.scala3-map code { font-size: 1.3rem; background: none; border: 0; padding: 0; color: var(--ink); }
.scala3-map td:last-child code { color: var(--hl); font-weight: 600; }
.fig .scala3-map tr:last-child td { border-bottom: 0; }
@media (max-width: 640px) {
  .scala3-map, .scala3-map tbody, .scala3-map tr, .scala3-map td { display: block; width: auto; }
  .scala3-map thead { display: none; }
  .scala3-map td { border-bottom: 0; padding: 0.15rem 0; }
  .scala3-map td:first-child { width: auto; font-weight: 600; padding-top: 0.9rem; }
  .scala3-map tr { border-bottom: 0.1rem solid var(--rule); padding-bottom: 0.8rem; }
}
</style>
