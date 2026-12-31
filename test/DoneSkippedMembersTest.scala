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

trait Dependency:
  type T

class IntDependency extends Dependency:
  type T = Int

trait Unsupported:
  def plain: Int
  def higherKinded[F[_]](a: F[Int]): Int = 1
  def selfBounded[A <: Comparable[A]](a: A): A = a
  def singleton[A](a: A): a.type = a
  def interleaved(a: Int)[B](b: B): B = b
  def byName(a: => Int): Int = a
  def dependentResult(d: Dependency): Option[d.T] = None
  def dependentParameter(d: Dependency)(t: d.T): Int = 2

class AliasDependent:
  def get(d: IntDependency): d.T = 3

trait Appending extends java.lang.Appendable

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

  test("concrete methods with unsupported signatures are not operations"):
    assertEquals(labels[Unsupported], List("plain"))

  test("a skipped method keeps its implementation in a materialized instance"):
    val unsupported = Tuple1(() => 1).materializeTo[Unsupported]
    assertEquals(unsupported.plain, 1)
    assertEquals(unsupported.higherKinded(List(1)), 1)
    assertEquals(unsupported.interleaved(1)("b"), "b")

  test("types of methods declared in Java are not dependent"):
    assertEquals(labels[Appending], List("append", "append", "append"))

  test("a dependent type which is an alias is supported"):
    assertEquals(labels[AliasDependent], List("get"))

private type Labelled[l <: String] = DoneOperation { type Label = l }
private type LabelOf[Op] <: String = Op match
  case Labelled[l] => l
