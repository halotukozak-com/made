package halotukozak.made
package hidden

import language.experimental.captureChecking
import language.experimental.separationChecking

trait Abstract:
  protected def protectedDef: Int
  private[hidden] def privateInPkg(i: Int): Int
  protected[hidden] def protectedInPkg(a: Int, b: String): String
  protected val protectedVal: String
  private[hidden] val privateVal: Int
  protected def concrete: Int = 0
  private[hidden] def concreteInPkg: Int = 1

  private[made] def read: String =
    s"$protectedDef ${privateInPkg(2)} ${protectedInPkg(3, "c")} $protectedVal $privateVal $concrete $concreteInPkg"

trait Parent:
  protected def inherited: Int
  protected def redefined: Int
  private[made] def readParent: Int = inherited + redefined

trait Child extends Parent:
  override protected def redefined: Int = 10

abstract class AbstractClass:
  protected def sth: Int
  private[made] def read: Int = sth
