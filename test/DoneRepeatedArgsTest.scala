package halotukozak.made

class Summing:
  def now(as: Int*): Int = as.sum
  def later(as: => Int*): Int = as.sum

trait Counting:
  def count(as: => Int*): Int
  def countOf[A](as: => A*): Int

class DoneRepeatedArgsTest extends munit.FunSuite:

  test("apply takes a repeated parameter as a Seq, also a by-name one"):
    Done.derived[Summing].operations match
      case now *: later *: EmptyTuple =>
        assertEquals(now(Summing(), Tuple1(Seq(1, 2))), 3)
        assertEquals(later(Summing(), Tuple1(() => Seq(3, 4))), 7)

  test("a materialized instance passes by-name repeated arguments to the handler"):
    val counting = (
      (args: (as: ByName[Seq[Int]])) => args.as().sum,
      [A] => (args: (as: ByName[Seq[A]])) => args.as().size,
    ).materializeTo[Counting]

    assertEquals((counting.count(1, 2, 3), counting.countOf("a", "b")), (6, 2))
