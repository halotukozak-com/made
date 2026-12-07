# Capture checking

Capture checking is switched on per file, with

```scala
import language.experimental.captureChecking
```

right after the `package` clause, in sources and tests alike. Separation checking is switched on the same way, with
`import language.experimental.separationChecking` next to it (Scala 3.9.0 needs both). There is no global `-language:experimental.captureChecking`
flag: a file that cannot be checked yet stays out, with a comment at its top saying why, and is listed below.

Checked with Scala 3.9.0. Every file not listed here has capture checking and separation checking on.

`Done.derivedImpl` builds the `ParamLists` tuple type with `TypeRepr` rather than quoted-pattern matches, whose
inferred capture-set variables made the results stop conforming to the declared quoted types, and types each
operation it builds as `Expr[DoneOperation]`. The operation implementations behind `DoneOperation.EmptyApply` and
`SingleApply` take pure functions, since those traits have a pure self type and so may not capture anything.

## Files without capture and separation checking

Each issue says what has to happen before the file can be checked.

| File | Reason | Issue |
|---|---|---|
| `test/DefaultTypeTest.scala` | an inline match on the by-name `field.default` does not typecheck | [#224](https://github.com/halotukozak-com/made/issues/224) |
| `test/DoneTest.scala` | `Tuple.Map` over `op.InputElems` does not reduce | [#220](https://github.com/halotukozak-com/made/issues/220) |
| `test/EdgeCaseTypesTest.scala` | the compiler never finishes on more than 22 fields | [#223](https://github.com/halotukozak-com/made/issues/223) |
| `test/ElemTypesTest.scala` | `Tuple.Map` over `m.Elems` does not reduce | [#218](https://github.com/halotukozak-com/made/issues/218) |
| `test/FromTupleTest.scala` | `Tuple.Map` over `m.Elems` does not reduce | [#219](https://github.com/halotukozak-com/made/issues/219) |
| `test/MadeDefaultsTest.scala` | the compiler crashes on the `@whenAbsent` annotations | [#221](https://github.com/halotukozak-com/made/issues/221) |
| `test/example/fromMap/FromMapTest.scala` | the override check fails on Scala.js | [#225](https://github.com/halotukozak-com/made/issues/225) |
| `test/example/generated/GeneratedTest.scala` | the compiler crashes in match-type reduction | [#222](https://github.com/halotukozak-com/made/issues/222) |
