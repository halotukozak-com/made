package halotukozak.made

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.made.annotation.*

import scala.deriving.Mirror.Sum

class MadeTest extends munit.FunSuite:
  test("Made for case class") {
    val _: Made {
      type Type = SimpleCaseClass
      type Label = "SimpleCaseClass"
      type Elems = MadeFieldElem {
        type Type = Long
        type Label = "id"
        type Metadata = EmptyTuple
        type OuterType = SimpleCaseClass
        type Default = NotExists
      } *: MadeFieldElem {
        type Type = String
        type Label = "name"
        type Metadata = EmptyTuple
        type OuterType = SimpleCaseClass
        type Default = NotExists
      } *: EmptyTuple
      type Metadata = EmptyTuple
    } = Made.derived[SimpleCaseClass]
  }

  test("Made for case class with no fields") {
    val _: Made.Product {
      type Type = NoFields
      type Label = "NoFields"
      type Metadata = EmptyTuple
      type Elems = EmptyTuple
    } = Made.derived[NoFields]
  }

  test("Made for generic case class") {
    val _: Made.Product {
      type Type = Box[Int]
      type Label = "Box"
      type Metadata = EmptyTuple
      type Elems = MadeFieldElem {
        type Type = Int
        type Label = "a"
        type Metadata = EmptyTuple
        type OuterType = Box[Int]
        type Default = NotExists
      } *: EmptyTuple
    } = Made.derived[Box[Int]]
  }

  test("Made for enum") {
    val _: Made.Sum {
      type Type = SimpleEnum
      type Label = "SimpleEnum"
      type Metadata = EmptyTuple
      type Elems = MadeSubSingletonElem {
        type Type = SimpleEnum.Case1.type
        type Label = "Case1"
        type Metadata = EmptyTuple
      } *: MadeSubElem {
        type Type = SimpleEnum.Case2
        type Label = "Case2"
        type Metadata = EmptyTuple
      } *: EmptyTuple
    } = Made.derived[SimpleEnum]
  }

  test("Made for object") {
    val mirror: Made.Singleton {
      type Type = SimpleObject.type
      type Label = "SimpleObject"
      type Metadata = EmptyTuple
      type Elems = EmptyTuple
    } = Made.derived[SimpleObject.type]

    assert(mirror.value == SimpleObject)
  }

  test("Made for Unit") {
    val mirror: Made.Singleton {
      type Type = Unit
      type Label = "Unit"
      type Metadata = EmptyTuple
    } = Made.derived[Unit]
    assert(mirror.value == ())
  }

  test("Made for value class") {
    val mirror: Made.Product {
      type Type = ValueClass
      type Label = "ValueClass"
      type Metadata = EmptyTuple
    } = Made.derived[ValueClass]
    assert(mirror.fromUnsafeArray(Array("test")) == ValueClass("test"))
  }

  test("Made for @transparent case class") {
    val mirror: Made.Transparent {
      type Type = TransparentClass
      type Label = "TransparentClass"
      type Metadata = (Meta @transparent) *: EmptyTuple
      type ElemType = Int
      type Elems = MadeFieldElem {
        type Type = Int
        type Label = "int"
        type Metadata = EmptyTuple
        type OuterType = TransparentClass
        type Default = NotExists
      } *: EmptyTuple
    } = Made.derived[TransparentClass]

    val tc = TransparentClass(42)
    assert(mirror.unwrap(tc) == 42)
    assert(mirror.wrap(42) == tc)
  }

  test("getAnnotation and hasAnnotation") {
    val mirror = Made.derived[AnnotatedCaseClass]
    summon[mirror.Metadata =:= ((Meta @Annotation2) *: (Meta @Annotation1) *: EmptyTuple)]

    assert(mirror.hasAnnotation[Annotation1])
    assert(mirror.hasAnnotation[Annotation2])
    assert(!mirror.hasAnnotation[Annotation3])

    assert(mirror.getAnnotation[Annotation1] != NotExists)
    assert(mirror.getAnnotation[Annotation2] != NotExists)
    assert(mirror.getAnnotation[Annotation3] == NotExists)
  }

  test("parametrized annotation") {
    val mirror = Made.derived[ParamAnnotated]
    val annot = mirror.getAnnotation[ParamAnnotation]
    assert(annot.value == "foo")
  }

  test("Made with annotations") {
    val _: Made {
      type Metadata = (Meta @Annotation2) *: (Meta @Annotation1) *: EmptyTuple
    } = Made.derived[AnnotatedCaseClass]
  }

  test("Made with many annotations") {
    val _: Made {
      type Metadata = (Meta @Annotation3) *: (Meta @Annotation2) *: (Meta @Annotation1) *: EmptyTuple
    } = Made.derived[ManyAnnotated]
  }

  test("Made for enum with @name") {
    val _: Made.Sum {
      type Type = NamedEnum
      type Label = "NamedEnum"
      type Metadata = EmptyTuple
      type Elems <: MadeElem {
        type Type = NamedEnum.Case1.type
        type Label = "C1"
//        type Metadata = Meta @name("C1")
      } *: MadeElem {
        type Type = NamedEnum.Case2.type
        type Label = "Case2"
        type Metadata = EmptyTuple
      } *: EmptyTuple
    } = Made.derived[NamedEnum]
  }

  test("Made for recursive ADT") {
    val _: Made.Sum {
      type Type = Recursive
      type Label = "Recursive"
      type Metadata = EmptyTuple
      type Elems = MadeSubSingletonElem {
        type Type = Recursive.End.type
        type Label = "End"
        type Metadata = EmptyTuple
      } *: MadeSubElem {
        type Type = Recursive.Next
        type Label = "Next"
        type Metadata = EmptyTuple
      } *: EmptyTuple
    } = Made.derived[Recursive]
  }

  test("Made for ADT with mixed cases") {
    val _: Made.Sum {
      type Type = MixedADT
      type Label = "MixedADT"
      type Metadata = EmptyTuple
      type Elems = MadeSubElem {
        type Type = MixedADT.CaseClass
        type Label = "CaseClass"
        type Metadata = EmptyTuple
      } *: MadeSubSingletonElem {
        type Type = MixedADT.CaseObj.type
        type Label = "CaseObj"
        type Metadata = EmptyTuple
      } *: EmptyTuple
    } = Made.derived[MixedADT]
  }

  test("Made should include @generated members") {
    val m: Made {
      type Type = HasGenerated
      type Label = "HasGenerated"
      type Metadata = EmptyTuple
      type Elems = MadeFieldElem {
        type Type = String
        type Label = "str"
        type Metadata = EmptyTuple
        type OuterType = HasGenerated
        type Default = NotExists
      } *: EmptyTuple
      type GeneratedElems = GeneratedMadeElem {
        type OuterType = HasGenerated
        type Type = Int
        type Label = "gen"
        type Metadata = (Meta @generated) *: EmptyTuple
      } *: EmptyTuple
    } = Made.derived[HasGenerated]

    val instance = HasGenerated("test")
    assert(m.generatedElems(0).apply(instance) == 4)
  }

  test("Made for HK case class") {
    val _: Made.Product {
      type Type = HKBox[List]
      type Label = "HKBox"
      type Metadata = EmptyTuple
      type Elems = MadeFieldElem {
        type Type = List[Int]
        type Label = "fa"
        type Metadata = EmptyTuple
        type OuterType = HKBox[List]
        type Default = NotExists
      } *: EmptyTuple
    } = Made.derived[HKBox[List]]
  }

  test("Made for HK sum") {
    val _: Made.Sum {
      type Type = HKADT[List, Int]
      type Label = "HKADT"
      type Metadata = EmptyTuple
      type Elems = MadeSubElem {
        type Type = HKADT.Case1[List, Int]
        type Label = "Case1"
        type Metadata = EmptyTuple
      } *: MadeSubElem {
        type Type = HKADT.Case2[List, Int]
        type Label = "Case2"
        type Metadata = EmptyTuple
      } *: EmptyTuple
    } = Made.derived[HKADT[List, Int]]
  }

  test("Made for recursive case class") {
    val _: Made.Product {
      type Type = Recursive.Next
      type Label = "Next"
      type Metadata = EmptyTuple
      type Elems = MadeFieldElem {
        type Type = Recursive
        type Label = "r"
        type Metadata = EmptyTuple
        type OuterType = Recursive.Next
        type Default = NotExists
      } *: EmptyTuple
    } = Made.derived[Recursive.Next]
  }

  test("fromUnsafeArray for recursive case class") {
    val mirror = Made.derived[Recursive.Next]
    val result = mirror.fromUnsafeArray(Array(Recursive.End))
    assert(result == Recursive.Next(Recursive.End))
  }

  test("Made for recursive case class with Option") {
    val _: Made.Product {
      type Type = RecTree
      type Label = "RecTree"
      type Metadata = EmptyTuple
      type Elems = MadeFieldElem {
        type Type = Int
        type Label = "value"
        type Metadata = EmptyTuple
        type OuterType = RecTree
        type Default = NotExists
      } *: MadeFieldElem {
        type Type = Option[RecTree]
        type Label = "left"
        type Metadata = EmptyTuple
        type OuterType = RecTree
        type Default = NotExists
      } *: MadeFieldElem {
        type Type = Option[RecTree]
        type Label = "right"
        type Metadata = EmptyTuple
        type OuterType = RecTree
        type Default = NotExists
      } *: EmptyTuple
    } = Made.derived[RecTree]
  }

  test("fromUnsafeArray for recursive case class with Option") {
    val mirror = Made.derived[RecTree]
    val leaf = RecTree(1, None, None)
    val tree = RecTree(0, Some(leaf), None)
    val result = mirror.fromUnsafeArray(Array(0, Some(leaf), None))
    assert(result == tree)
  }

  test("Made for case class with wildcard") {
    val _: Made.Product {
      type Type = Box[?]
      type Label = "Box"
      type Metadata = EmptyTuple;
      type Elems <: MadeElem {
        type Label = "a"
        type Metadata = EmptyTuple
      } *: EmptyTuple
    } = Made.derived[Box[?]]
  }

  test("fromUnsafeArray for simple case class") {
    val mirror = Made.derived[SimpleCaseClass]
    val result = mirror.fromUnsafeArray(Array(42L, "test"))
    assert(result == SimpleCaseClass(42L, "test"))
  }

  test("fromUnsafeArray for case class with no fields") {
    val mirror = Made.derived[NoFields]
    val result = mirror.fromUnsafeArray(Array.empty)
    assert(result == NoFields())
  }

  test("fromUnsafeArray for generic case class") {
    val mirror = Made.derived[Box[String]]
    val result = mirror.fromUnsafeArray(Array("content"))
    assert(result == Box("content"))
  }

  test("MadeElem.hasAnnotation on generated elem finds @generated") {
    val mirror = Made.derived[HasGenerated]
    val gen *: EmptyTuple = mirror.generatedElems

    assert(gen.hasAnnotation[generated])
    assert(!gen.hasAnnotation[Annotation1])
  }

  test("MadeElem.getAnnotation on generated elem returns the instance for @generated") {
    val mirror = Made.derived[HasGenerated]
    val gen *: EmptyTuple = mirror.generatedElems

    assert(gen.getAnnotation[generated] != NotExists)
    assert(gen.getAnnotation[Annotation1] == NotExists)
  }

  test("MadeElem.hasAnnotation returns false for unannotated field") {
    val mirror = Made.derived[SimpleCaseClass]
    val id *: name *: EmptyTuple = mirror.elems

    assert(!id.hasAnnotation[Annotation1])
    assert(!id.hasAnnotation[generated])
    assert(!name.hasAnnotation[Annotation1])
  }

  test("MadeElem.getAnnotation returns NotExists for unannotated field") {
    val mirror = Made.derived[SimpleCaseClass]
    val id *: name *: EmptyTuple = mirror.elems

    assert(id.getAnnotation[Annotation1] == NotExists)
    assert(name.getAnnotation[Annotation1] == NotExists)
  }

  test("MadeElem.hasAnnotation with custom annotation on generated member") {
    val mirror = Made.derived[HasCustomAnnotatedGenerated]
    val gen *: EmptyTuple = mirror.generatedElems

    assert(gen.hasAnnotation[generated])
    assert(gen.hasAnnotation[Annotation1])
    assert(!gen.hasAnnotation[Annotation2])
  }

  test("MadeElem.getAnnotation with custom annotation on generated member") {
    val mirror = Made.derived[HasCustomAnnotatedGenerated]
    val gen *: EmptyTuple = mirror.generatedElems

    assert(gen.getAnnotation[generated] != NotExists)
    assert(gen.getAnnotation[Annotation1] != NotExists)
    assert(gen.getAnnotation[Annotation2] == NotExists)
  }

  test("MadeElem.getAnnotation retrieves parametrized annotation from generated member") {
    val mirror = Made.derived[HasParamAnnotatedGenerated]
    val gen *: EmptyTuple = mirror.generatedElems

    val annot = gen.getAnnotation[ParamAnnotation]
    assert(annot.value == "gen-param")
  }

  test("MadeElem.hasAnnotation on multiple generated elems") {
    val mirror = Made.derived[HasMultipleGenerated]
    val g1 *: g2 *: EmptyTuple = mirror.generatedElems

    assert(g1.hasAnnotation[generated])
    assert(g1.hasAnnotation[Annotation1])
    assert(!g1.hasAnnotation[Annotation2])

    assert(g2.hasAnnotation[generated])
    assert(!g2.hasAnnotation[Annotation1])
    assert(g2.hasAnnotation[Annotation2])
  }

  test("MadeElem.getAnnotation on multiple generated elems") {
    val mirror = Made.derived[HasMultipleGenerated]
    val g1 *: g2 *: EmptyTuple = mirror.generatedElems

    assert(g1.getAnnotation[Annotation1] != NotExists)
    assert(g1.getAnnotation[Annotation2] == NotExists)

    assert(g2.getAnnotation[Annotation1] == NotExists)
    assert(g2.getAnnotation[Annotation2] != NotExists)
  }

  test("inherit name") {
    val mirror = Made.derived[InheritedName]
    val fieldElem *: EmptyTuple = mirror.elems
    summon[fieldElem.Label =:= "customName"]
  }

  test("Made exposes the companion object for a case class") {
    val mirror: Made.Product {
      type Type = SimpleCaseClass
      type Companion = SimpleCaseClass.type
    } = Made.derived[SimpleCaseClass]

    assert(mirror.companion eq SimpleCaseClass)
  }

  test("Made exposes the companion object for a generic case class") {
    val mirror: Made.Product {
      type Type = Box[Int]
      type Companion = Box.type
    } = Made.derived[Box[Int]]

    assert(mirror.companion eq Box)
  }

  test("Made exposes the companion object for an enum") {
    val mirror: Made.Sum {
      type Type = SimpleEnum
      type Companion = SimpleEnum.type
    } = Made.derived[SimpleEnum]

    assert(mirror.companion eq SimpleEnum)
  }

  test("Made exposes the explicit companion object for a sealed trait") {
    val mirror: Made.Sum {
      type Type = MixedADT
      type Companion = MixedADT.type
    } = Made.derived[MixedADT]

    assert(mirror.companion eq MixedADT)
  }

  test("Made exposes the companion object for a value class") {
    val mirror: Made.Product {
      type Type = ValueClass
      type Companion = ValueClass.type
    } = Made.derived[ValueClass]

    assert(mirror.companion eq ValueClass)
  }

  test("Made exposes the companion object for a @transparent case class") {
    val mirror: Made.Transparent {
      type Type = TransparentClass
      type Companion = TransparentClass.type
    } = Made.derived[TransparentClass]

    assert(mirror.companion eq TransparentClass)
  }

  test("Made companion is NotExists for a singleton object without its own companion") {
    val mirror: Made.Singleton {
      type Type = SimpleObject.type
      type Companion = NotExists
    } = Made.derived[SimpleObject.type]

    assertEquals(mirror.companion, NotExists)
  }

  test("Made companion is NotExists for Unit") {
    val mirror: Made.Singleton {
      type Type = Unit
      type Companion = NotExists
    } = Made.derived[Unit]

    assertEquals(mirror.companion, NotExists)
  }

  test("Made.companion is the companion object when one is present") {
    val mirror = Made.derived[SimpleCaseClass]

    assert(mirror.companion eq SimpleCaseClass)
  }

  test("Made preserves the companion object's own type members") {
    val mirror = Made.derived[HasCompanionObject]
    summon[mirror.companion.AbstractType =:= String]
  }

sealed trait MixedADT
sealed trait HKADT[F[_], T]
case class SimpleCaseClass(id: Long, name: String)
case class NoFields()
enum SimpleEnum:
  case Case1
  case Case2(data: String)
case class ValueClass(str: String) extends AnyVal
@transparent
case class TransparentClass(int: Int)
case class ParamAnnotation(value: String) extends MetaAnnotation
@ParamAnnotation("foo")
case class ParamAnnotated(id: Int)
case class Box[T](a: T)
enum NamedEnum:
  @name("C1") case Case1
  case Case2
class Annotation1 extends MetaAnnotation
class Annotation2 extends MetaAnnotation
class Annotation3 extends MetaAnnotation
@Annotation1 @Annotation2
case class AnnotatedCaseClass()
@Annotation1 @Annotation2 @Annotation3
case class ManyAnnotated()
enum Recursive:
  case End
  case Next(r: Recursive)
case class HasGenerated(str: String):
  @generated def gen: Int = str.length
case class HKBox[F[_]](fa: F[Int])
object HKADT:
  case class Case1[F[_], T](a: T) extends HKADT[F, T]
  case class Case2[F[_], T](fa: F[T]) extends HKADT[F, T]
case class RecTree(value: Int, left: Option[RecTree], right: Option[RecTree])
case object SimpleObject
object MixedADT:
  case class CaseClass(v: Int) extends MixedADT
  case object CaseObj extends MixedADT

trait TraitWithName:
  @name("customName")
  def field: String

case class InheritedName(field: String) extends TraitWithName

case class HasCustomAnnotatedGenerated(x: Int):
  @generated @Annotation1 def tag: String = x.toString

case class HasParamAnnotatedGenerated(x: Int):
  @generated @ParamAnnotation("gen-param") def info: String = s"x=$x"

case class HasMultipleGenerated(x: Int):
  @generated @Annotation1 def first: String = x.toString
  @generated @Annotation2 def second: Int = x * 2

case class HasCompanionObject(x: Int)

object HasCompanionObject:
  type AbstractType = String
