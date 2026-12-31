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

private type Labelled[l <: String] = DoneOperation { type Label = l }
private type LabelOf[Op] <: String = Op match
  case Labelled[l] => l
