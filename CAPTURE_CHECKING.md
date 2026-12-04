# Capture checking

Capture checking is switched on per file, with

```scala
import language.experimental.captureChecking
```

right after the `package` clause, in sources and tests alike. Separation checking is switched on the same way, with
`import language.experimental.separationChecking` next to it (Scala 3.9.0 needs both). There is no global `-language:experimental.captureChecking`
flag: a file that cannot be checked yet stays out, with a comment at its top saying why, and is listed below.

Checked with Scala 3.9.0. Every file not listed here has capture checking and separation checking on.

## Files without capture checking

### Sources

| File              | Reason                                                       |
|-------------------|--------------------------------------------------------------|
| `made/Done.scala` | [Quoted patterns infer capture sets](#quoted-patterns-infer-capture-sets) |
| `made/annotation/whenAbsent.scala` | [Fails under coverage instrumentation](#fails-under-coverage-instrumentation) |

### Tests

| File                                  | Reason                                                                      |
|---------------------------------------|-----------------------------------------------------------------------------|
| `test/DefaultTypeTest.scala`          | [By-name `default`](#by-name-default)                                       |
| `test/DoneTest.scala`                 | [Match types do not reduce](#match-types-do-not-reduce)                     |
| `test/ElemTypesTest.scala`            | [Match types do not reduce](#match-types-do-not-reduce)                     |
| `test/FromTupleTest.scala`            | [Match types do not reduce](#match-types-do-not-reduce)                     |
| `test/PathDependentEvidenceTest.scala`| [Match types do not reduce](#match-types-do-not-reduce)                     |
| `test/EdgeCaseTypesTest.scala`        | [Compiler never finishes](#compiler-never-finishes)                         |
| `test/MadeDefaultsTest.scala`         | [Compiler crash on `@whenAbsent`](#compiler-crash-on-whenabsent)            |
| `test/example/transparent/TransparentWrappingTest.scala` | [Inlined overrides fail](#inlined-overrides-fail) |
| `test/example/show/ShowTest.scala` | [Inlined overrides fail](#inlined-overrides-fail) (Scala.js only) |
| `test/example/fromMap/FromMapTest.scala` | [Inlined overrides fail](#inlined-overrides-fail) (Scala.js only) |
| `test/example/generated/GeneratedTest.scala` | [Compiler crash in match-type reduction](#compiler-crash-in-match-type-reduction) |

## Files with capture checking but without separation checking

| File | Reason |
|------|--------|
| `test/util/SnippetCompiler.scala` | [Array to a Java API](#array-to-a-java-api) |

## Reasons

### Fails under coverage instrumentation

`whenAbsent.scala` passes capture checking in a plain build, but CI compiles with coverage instrumentation
(`-coverage-out`), and the instrumented macro does not:

```
Found:    Type[whenAbsent[T]{val v: () ?->{any} T}]
Required: Type[whenAbsent[T]]
Note that capability `any` cannot flow into capture set {any} of value $8$.
```

### Quoted patterns infer capture sets

The `Done` macro builds its types with quoted-pattern matches such as `case '[type nT <: Int; nT] => Type.of[nT *: acc]`.
Under capture checking the types of the branches get capture-set variables and no longer conform to the declared
quoted types:

```
Found:    Type[? >: (Nothing *: ((Nothing & Tuple)^'s1))^'s2 <: (Int *: (Tuple^'s3))^'s4]^'s5
Required: Type[? >: (Nothing *: (acc^'s6))^'s7 <: (Int *: (acc^'s8))^'s9]^'s10
```

### Match types do not reduce

Under capture checking a tuple type, or a path-dependent tuple member such as `m.Elems` or `op.InputElems`, is
inferred with a capture-set variable, and a match type over it no longer reduces:

```
Required: Tuple.Map[addOp.InputElems^<fluid>, InputElem.ExtractOf]^<fluid>
Note: a match type could not be fully reduced:
  trying to reduce  Tuple.Map[addOp.InputElems^<fluid>, InputElem.ExtractOf]
  failed since selector addOp.InputElems^<fluid>
  does not match  case h *: t => ...
```

It shows up with the standard `Tuple.Map` (`ElemTypes`, `fromTuple`, `Done` operation inputs) and with the
commons `containsOnly.Loop` evidence (see the
[commons notes](https://github.com/halotukozak-com/commons/pull/103)). It is a compiler
limitation, and it affects every capture-checked caller of these members, not only the tests. A
dependency-free reproduction fails on 3.9.0 and 3.10.1; the 3.11 nightly fixes tuples of primitives only.

### By-name `default`

`MadeFieldElem.default` is a by-name member. Under capture checking an `inline match` on `field.default` sees its
by-name type `-> y.Default` rather than `y.Default`, and the element projections `(... & MadeFieldElem)#Default`
no longer conform:

```
Found:    y.Default
Required: (y.default : -> y.Default)
```

### Compiler never finishes

With capture checking on, compiling this file does not terminate (stopped after 4 minutes). A thread dump shows the
compiler recursing in the capture checker's setup phase, `cc.Setup.toCapturing` → `mapFollowingAliases` →
`mapArgs`, on the types `Made.derived` produces. The same happens in commons.

The trigger is `Made.derived` on a case class with more than 22 fields (`Big`). 22 fields compile in seconds, 23 do
not finish, on 3.9.0 and on the 3.11 nightly.

### Compiler crash on `@whenAbsent`

`whenAbsent` takes its value by name, `whenAbsent[T](v: => T)`, which the compiler shows as `() ?=> T`. With capture
checking on, reading the default of a `@whenAbsent(Option(42)) a: Option[Int]` field through `Made.derived` crashes
the compiler in the `cc` phase (a `String` value does not):

```
unhandled exception while running cc on test/MadeDefaultsTest.scala
dotty.tools.dotc.core.TypeError: invalid new prefix [T] =>> whenAbsent[T]{val v: () ?->'s1 T}^'s2
  cannot replace whenAbsent in type (whenAbsent#<init> : [T](v: () ?=> T): whenAbsent[T])
```

Capture-checked callers that use `@whenAbsent` with such values are likely to hit it too. It no longer crashes on
the 3.11 nightly (`3.11.0-RC1-bin-20261202-f4a7917-NIGHTLY`).

### Compiler crash in match-type reduction

With capture checking on, the compiler crashes in the `cc` phase on this file: reducing a match type, it meets a
`MatchCase` that carries a capture annotation, which `MatchTypeCaseSpec.analyze` does not expect:

```
unhandled exception while running cc on test/example/generated/GeneratedTest.scala
scala.MatchError: AnnotatedType(AppliedType(TypeRef(..., class MatchCase), List(AnnotatedType(EmptyTuple, CaptureAnnotation(...)), Nothing)), CaptureAnnotation(Var41219{}, false))
  at dotty.tools.dotc.core.Types$MatchTypeCaseSpec$.analyze(Types.scala:5424)
```

### Inlined overrides fail

The example `Codec.derived` inlines an anonymous `Codec[T]` whose methods take a `T`. Under capture checking the
parameter types of the inlined override and of the overridden method get different capture-set variables, and the
override check rejects them:

```
error overriding method encode in trait Codec of type (value: Email^'s1): String;
  method encode of type (value: Email^'s3): String has incompatible type
```

`ShowTest` and `FromMapTest` (the example `Show.derived` and `FromMap.derived`) compile on the JVM but fail the
same way on Scala.js, so they are left out as well:

```
error overriding method show in trait Show of type (value: User^'s1): String;
  method show of type (value: (User & Product)^'s6): String has incompatible type
```

### Array to a Java API

`SnippetCompiler` passes `options.concat(...).toArray` to `Driver.process`. With separation checking the array has the
type `Array[String]^{any.rd}`, and the parameter asks for `Array[String]^{}`.
