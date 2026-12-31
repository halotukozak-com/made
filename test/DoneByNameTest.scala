package halotukozak.made

// capture and separation checking are off here: `Tuple.Map` over `op.InputElems` does not reduce
// https://github.com/halotukozak-com/made/issues/220

trait Lazily:
  def orElse(default: => Int): Int
  def both[A](first: => A)(second: => A): (A, A)

class Twice:
  def twice(x: => Int): Int = x + x
  def pick[A](use: Boolean, value: => A, other: A): A = if use then value else other

class DoneByNameTest extends munit.FunSuite:

  test("a handler takes a by-name parameter as a thunk and decides when to evaluate it"):
    var evaluated = 0
    def next(): Int =
      evaluated += 1
      evaluated
    var calls = 0
    val lazily = (
      (args: (default: ByName[Int])) =>
        calls += 1
        if calls == 1 then 0 else args.default() * 10 + args.default()
      ,
      [A] => (args: (first: ByName[A], second: ByName[A])) => (args.second(), args.first()),
    ).materializeTo[Lazily]

    assertEquals(lazily.orElse(next()), 0)
    assertEquals(evaluated, 0)
    assertEquals(lazily.orElse(next()), 12)
    assertEquals(lazily.both(next())(next()), (3, 4))

  test("apply and bind take a thunk for a by-name parameter"):
    var evaluated = 0
    val value = () =>
      evaluated += 1
      evaluated
    val twice = Twice()
    Done.derived[Twice].operations match
      case double *: pick *: EmptyTuple =>
        val _: Tuple1[ByName[Int]] = null.asInstanceOf[Tuple.Map[double.InputElems, InputElem.ExtractOf]]
        assertEquals(double.apply(twice, Tuple1(value)), 3)
        assertEquals(pick.bind(twice)[Int]((use = false, value = value, other = 0)), 0)
        assertEquals(evaluated, 2)
        assertEquals(pick.bind(twice)[Int]((use = true, value = value, other = 0)), 3)
