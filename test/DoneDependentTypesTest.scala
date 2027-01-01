//> using target.platform jvm

package halotukozak.made

trait JavaAnnotated extends java.lang.reflect.AnnotatedElement

class DoneDependentTypesTest extends munit.FunSuite:

  test("types of generic methods declared in Java are not dependent"):
    Done.derived[JavaAnnotated]: Unit
