package halotukozak.made

class Wide:
  def sum(
    a1: Int,
    a2: Int,
    a3: Int,
    a4: Int,
    a5: Int,
    a6: Int,
    a7: Int,
    a8: Int,
    a9: Int,
    a10: Int,
    a11: Int,
    a12: Int,
    a13: Int,
    a14: Int,
    a15: Int,
    a16: Int,
    a17: Int,
    a18: Int,
    a19: Int,
    a20: Int,
    a21: Int,
    a22: Int,
    a23: Int,
  ): Int =
    a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11 + a12 + a13 + a14 + a15 + a16 + a17 + a18 + a19 + a20 + a21 +
      a22 + a23

trait WideService:
  def sum(
    a1: Int,
    a2: Int,
    a3: Int,
    a4: Int,
    a5: Int,
    a6: Int,
    a7: Int,
    a8: Int,
    a9: Int,
    a10: Int,
    a11: Int,
    a12: Int,
    a13: Int,
    a14: Int,
    a15: Int,
    a16: Int,
    a17: Int,
    a18: Int,
    a19: Int,
    a20: Int,
    a21: Int,
    a22: Int,
    a23: Int,
  ): Int

class DoneManyParamsTest extends munit.FunSuite:

  test("a materialized method passes more than 22 arguments to its handler"):
    val service = Tuple1(
      (args: (
        a1: Int,
        a2: Int,
        a3: Int,
        a4: Int,
        a5: Int,
        a6: Int,
        a7: Int,
        a8: Int,
        a9: Int,
        a10: Int,
        a11: Int,
        a12: Int,
        a13: Int,
        a14: Int,
        a15: Int,
        a16: Int,
        a17: Int,
        a18: Int,
        a19: Int,
        a20: Int,
        a21: Int,
        a22: Int,
        a23: Int,
      )) =>
        args.a1 + args.a2 + args.a3 + args.a4 + args.a5 + args.a6 + args.a7 + args.a8 + args.a9 + args.a10 + args.a11 +
          args.a12 + args.a13 + args.a14 + args.a15 + args.a16 + args.a17 + args.a18 + args.a19 + args.a20 + args.a21 +
          args.a22 + args.a23,
    ).materializeTo[WideService]

    assertEquals(service.sum(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23), 276)

  test("a derived operation takes more than 22 arguments"):
    val op *: EmptyTuple = Done.derived[Wide].operations

    assertEquals(
      op.apply(new Wide, (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)),
      276,
    )
