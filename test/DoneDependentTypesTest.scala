//> using target.platform jvm

package halotukozak.made

trait AliasDependency:
  type T

class IntAliasDependency extends AliasDependency:
  type T = Int

class AliasDependent:
  def get(d: IntAliasDependency): d.T = 3

trait JavaAppending extends java.lang.Appendable

trait JavaAnnotated extends java.lang.reflect.AnnotatedElement

class DoneDependentTypesTest extends munit.FunSuite:

  test("types of generic methods declared in Java are not dependent"):
    Done.derived[JavaAnnotated]: Unit

  test("types of methods declared in Java are not dependent"):
    Done.derived[JavaAppending]: Unit

  test("a dependent type which is an alias is supported"):
    Done.derived[AliasDependent].operations match
      case op *: EmptyTuple => summon[op.OutputType =:= Int]: Unit
