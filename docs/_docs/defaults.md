---
title: Default Values
order: 3
---

# Default Values

This guide explains how M&DE resolves default values for product fields during derivation. When you derive a type class
that constructs product instances from partial data - a JSON decoder, a config loader, a builder - you need to know
which fields have fallback values and what those values are. M&DE makes this available through `MadeFieldElem.default`,
a method on each field element whose static type, `MadeFieldElem.Default`, is the field's `Type` when a default
exists and `NotExists` when it does not.

The default value for each field is determined by a three-level priority chain. The M&DE macro inspects annotations and
constructor signatures at compile time, selects the highest-priority source, and bakes the result into the field
element. At runtime, calling `.default` simply returns the pre-computed value (or `NotExists` if none is available) -
there is no reflection or annotation processing at runtime.

This guide assumes you have read the [type class derivation guide](deriving-show.md) and understand Made mirrors,
`MadeFieldElem`, and the `constValueTuple` pattern for label extraction.

## The Priority Chain

M&DE resolves default values using the following priority chain (first match wins):

1. `@whenAbsent(value)` - explicit annotation default (highest priority)
2. `@optionalParam` - uses the `SingletonBranch` type class to produce an empty value
3. Constructor default - Scala's standard default parameter value
4. `NotExists` - no default available

The following type demonstrates all four levels in a single definition. The `host` field has no default. The `port`
field has both `@whenAbsent(8080)` and a constructor default of `0` - the annotation wins. The `timeout` field uses
`@optionalParam`, which summons `SingletonBranch[Option]` to produce `None`. The `retries` field uses a plain constructor
default.

```scala
import halotukozak.made.*
import halotukozak.made.annotation.*
import scala.compiletime.*

case class Config(host: String, @whenAbsent(8080) port: Int = 0, @optionalParam timeout: Option[Int], retries: Int = 3)

val mirror = Made.derived[Config]
val (host, port, timeout, retries) = mirror.elems

assert(host.default == NotExists)
assert(port.default == 8080)
assert(timeout.default == None)
assert(retries.default == 3)
```

## @whenAbsent: Annotation Defaults

`@whenAbsent[T](v: => T)` provides an explicit default value with the highest priority in the resolution chain. The
value is by-name, meaning it is evaluated lazily each time `.default` is called on the corresponding `MadeFieldElem`.

When a field carries both `@whenAbsent` and a constructor default, the annotation value always wins. This is the
intended design: `@whenAbsent` exists precisely so that derivation authors can assign a different default than the one
used by direct construction.

```scala
import halotukozak.made.*
import halotukozak.made.annotation.*

case class WithWhenAbsent(@whenAbsent(42) a: Int = 0)

val mirror = Made.derived[WithWhenAbsent]
val elem *: EmptyTuple = mirror.elems

assert(elem.default == 42)
assert(WithWhenAbsent().a == 0)
```

The assertion shows that `elem.default` returns `42` (from the annotation), while `WithWhenAbsent()` constructs
with `a = 0` (the constructor default). The two values are intentionally different - the annotation controls what
derivation code sees, while the constructor default controls what direct callers get.

## whenAbsent.value: Keeping Values in Sync

When you want the annotation value and the constructor default to agree, the two values can easily diverge. If you write
`@whenAbsent(8080) port: Int = 8080` and later change one but forget the other, derivation code and direct construction
will silently produce different results.

The `whenAbsent.value` macro solves this. It reads the `@whenAbsent` annotation value at compile time and uses it as the
constructor default. Both paths - direct construction via `ServerConfig()` and derivation via
`MadeFieldElem.default` - produce the same value from a single source of truth.

```scala
import halotukozak.made.*
import halotukozak.made.annotation.*

case class ServerConfig(@whenAbsent(8080) port: Int = whenAbsent.value)

assert(ServerConfig().port == 8080)

val mirror = Made.derived[ServerConfig]
val elem *: EmptyTuple = mirror.elems

assert(elem.default == 8080)
```

## @optionalParam and SingletonBranch

`@optionalParam` marks a field as optional. When M&DE encounters this annotation, it summons `SingletonBranch[F]` from
`halotukozak.commons` at compile time, where the field's type is `F[A]`, and uses its `empty` value. This sits at
priority level 2 - below `@whenAbsent` but above constructor defaults.

`SingletonBranch` is the extension point. `commons` ships instances for `Option[A]` (empty is `None`) and `A | Null`
(empty is `null`). Use `-Yexplicit-nulls`: without it every reference type admits `null`, so `@optionalParam` would default any such field to `null`.

```scala
import halotukozak.made.*
import halotukozak.made.annotation.*

case class Request(@optionalParam body: Option[String], @optionalParam header: String | Null, query: Option[String])

val mirror = Made.derived[Request]
val (body, header, query) = mirror.elems

assert(body.default == None)
assert(header.default == null)
assert(query.default == NotExists)
```

The `query` field has type `Option[String]` but no `@optionalParam` annotation and no constructor default, so its
`default` is `NotExists` (meaning "no default available", not the `Option[String]` value `None`).

To support your own optional types, provide a `SingletonBranch` instance. The following example defines a
`Slot[A]` type, which is either empty or full, and an instance for it, then uses `@optionalParam` on a field of that type.

```scala
import halotukozak.commons.SingletonBranch
import halotukozak.made.*
import halotukozak.made.annotation.*

enum Slot[+A]:
  case Empty extends Slot[Nothing]
  case Full(value: A)

given SingletonBranch[Slot]:
  type Failed[T] = Slot.Empty.type
  type Valued[T] = Slot.Full[T]
  def fromValue[T](a: T): Slot.Full[T] = Slot.Full(a)
  def empty[T]: Slot.Empty.type = Slot.Empty
  def value[A](elem: Slot[A]): A = elem match
    case Slot.Full(value) => value
    case Slot.Empty => throw java.util.NoSuchElementException("value on Empty")
  def hasValue[A](elem: Slot[A]): Boolean = elem != Slot.Empty
  def hasError[A](elem: Slot[A]): Boolean = elem == Slot.Empty
  def error[A](elem: Slot[A]): Null = null

case class Settings(@optionalParam label: Slot[String])

val mirror = Made.derived[Settings]
val elem *: EmptyTuple = mirror.elems

assert(elem.default == Slot.Empty)
```

## Using Defaults in Derivation

The practical payoff of default values is enabling partial construction. The following example defines a `FromMap[T]`
type class that builds a `T` from a `Map[String, Any]`, falling back to `MadeFieldElem.default` when a key is missing.

The derivation function summons a `Made.Of[T]` mirror (which the `transparent inline given` resolves to `Made.Product`
at the expansion site), extracts field labels via `constValueTuple`, and iterates the map to build an array of field
values. When a key is absent, it matches `elem.default` against `NotExists` to either fall back to the default value
or throw. A naive `.orElse(Option(elem.default))` would be wrong here: `NotExists` is a `case object`, not `null`, so
`Option(elem.default)` never produces `None` even when no default exists - the missing-key check would silently
never fire.

```scala
import halotukozak.made.*
import halotukozak.made.annotation.*
import scala.compiletime.*

trait FromMap[T]:
  def fromMap(map: Map[String, Any]): T

object FromMap:
  inline given derived[T](using m: Made.Of[T]): FromMap[T] = inline m match
    case given Made.ProductOf[T] => derivedProduct[T]
    case _ => compiletime.error("Cannot derive FromMap")

  inline private def derivedProduct[T](using m: Made.ProductOf[T]): FromMap[T] = source =>
    val labels = compiletime.constValueTuple[m.ElemLabels].toList.asInstanceOf[List[String]]
    val elems = m.elems.toList.asInstanceOf[List[MadeFieldElem]]

    val values = labels
      .zip(elems)
      .map: (label, elem) =>
        source.getOrElse(
          label,
          elem.default match
            case NotExists => throw IllegalArgumentException(s"Missing key '$label' with no default")
            case d => d,
        )

    m.fromUnsafeArray(values.toArray)


case class User(name: String, age: Int = 25, @optionalParam address: Option[String]) derives FromMap

val alice = summon[FromMap[User]].fromMap(Map("name" -> "Alice", "age" -> 30))
assert(alice == User("Alice", 30, None))

val bob = summon[FromMap[User]].fromMap(Map("name" -> "Bob", "address" -> Some("Cracow")))
assert(bob == User("Bob", 25, Some("Cracow")))
```

The `User` type has a constructor default of `25` for `age` and optional address param. When the map contains only
`"name"`, the derivation falls back to `elem.default` (which is `25` and `None`) and constructs
`User("Alice", 25)`. Without the default, calling`fromMap(Map("name" -> "Alice"))` would throw an
`IllegalArgumentException`.

## Checking for a Default at Compile Time

The derivation above finds a missing default at run time. Each field element also carries a `Default` type member,
refined by the macro to the field's `Type` when a default exists and to `NotExists` when it does not (generated
members always have `Default = NotExists`). Because `default` returns `Default`, an `inline match` on it reduces
statically, so inline code can reject a field without a default during compilation.

The following example collects every field's default into a tuple and reports a compile error naming the first field
that has none.

```scala
import halotukozak.made.*
import scala.compiletime.*

transparent inline def defaults[Es <: Tuple](elems: Es): Tuple = inline erasedValue[Es] match
  case _: (head *: tail) =>
    val nonEmpty = elems.asInstanceOf[head *: tail]
    inline nonEmpty.head.asInstanceOf[head & MadeFieldElem].default match
      case _: NotExists => error("No default value for " + constValue[MadeElem.ExtractLabel[head]])
      case default => default *: defaults(nonEmpty.tail)
  case _: EmptyTuple => EmptyTuple

case class Point(x: Int = 0, y: Int = 0)
case class Named(name: String, size: Int = 1)

assert(defaults(Made.derived[Point].elems) == (0, 0))
// defaults(Made.derived[Named].elems)  // error: No default value for name
```
