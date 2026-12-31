package halotukozak.made

import language.experimental.captureChecking
import language.experimental.separationChecking

class Hidden(seed: Int):
  val shown: Int = seed
  private val cached: Int = seed + 1
  protected def guarded: Int = cached
  private[made] def internal: Int = guarded

final case class Sealed(id: Long, private val secret: String):
  private def peek: String = secret
  def length: Int = peek.length

class Polymorphic:
  def plain: Int = 1
  def pick[A](a: A): A = a

trait HasAbstractGeneric:
  def plain: Int
  def pick[A](a: A): A

class DoneSkippedMembersTest extends munit.FunSuite:

  inline private def labels[T]: List[String] =
    inline Done.derived[T] match
      case done => labelsOf[done.Operations]

  inline private def labelsOf[Ops <: Tuple]: List[String] = inline compiletime.erasedValue[Ops] match
    case _: EmptyTuple => Nil
    case _: (head *: tail) => compiletime.constValue[LabelOf[head]] :: labelsOf[tail]

  test("private and protected members are not operations"):
    assertEquals(labels[Hidden], List("shown"))

  test("private constructor parameters and methods of a case class are not operations"):
    assertEquals(labels[Sealed], List("id", "length"))

  test("methods with type parameters are not operations"):
    assertEquals(labels[Polymorphic], List("plain"))

  test("a trait with an abstract method with no operation cannot be materialized"):
    val errors = scala.compiletime.testing.typeCheckErrors(
      """Tuple1(() => 1).materializeTo[HasAbstractGeneric]""",
    )
    assert(errors.exists(_.message.contains("pick is abstract")), errors)

private type Labelled[l <: String] = DoneOperation { type Label = l }
private type LabelOf[Op] <: String = Op match
  case Labelled[l] => l
