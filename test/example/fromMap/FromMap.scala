package halotukozak.made
package example.fromMap

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.commons.toArrayOf

trait FromMap[T]:
  def fromMap(map: Map[String, Any]): T

object FromMap:
  inline given derived[T](using m: Made.Of[T]): FromMap[T] = inline m match
    case given Made.ProductOf[T] => derivedProduct[T]
    case _ => compiletime.error("Cannot derive FromMap")

  inline private def derivedProduct[T](using m: Made.ProductOf[T]): FromMap[T] = { source =>
    val labels = compiletime.constValueTuple[m.ElemLabels].toArrayOf[String]
    val elems = m.elems.toList.asInstanceOf[List[MadeFieldElem]]

    val values = labels
      .zip(elems)
      .map: (label, elem) =>
        source.getOrElse(
          label,
          elem.default match
            case NotExists => throw IllegalArgumentException(s"Missing key '$label' with no default")
            case d => d,
        )

    m.fromUnsafeArray(values.toArray)
  }
