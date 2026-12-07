package halotukozak.made.example.show

import language.experimental.captureChecking
import language.experimental.separationChecking

import halotukozak.made.annotation.transparent

case class User(name: String, age: Int) extends caps.Pure

@transparent
case class Email(value: String) extends caps.Pure

sealed trait Shape extends caps.Pure
case class Circle(radius: Double) extends Shape
case class Rectangle(width: Double, height: Double) extends Shape
case object Point extends Shape

case object Origin
