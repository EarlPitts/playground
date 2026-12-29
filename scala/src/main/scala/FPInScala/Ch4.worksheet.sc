def failingFn(i: Int): Int =
  val y: Int = throw Exception("fail!")
  try
    val x = 42 + 5
    x + y
  catch case e: Exception => 43

def mean(ns: List[Double]): Double =
  require(ns.nonEmpty)
  ns.sum / ns.length

mean(List(1, 2, 3))

enum Option[+A]:
  case Some(get: A)
  case None

  def map[B](f: A => B): Option[B] = this match
    case None    => None
    case Some(a) => Some(f(a))

  def flatMap[B](f: A => Option[B]): Option[B] =
    this.map(f).getOrElse(None)

  def getOrElse[B >: A](default: => B): B = this match
    case None    => default
    case Some(a) => a

  def orElse[B >: A](ob: => Option[B]): Option[B] =
    this.map(Some(_)).getOrElse(ob)

  def filter(p: A => Boolean): Option[A] =
    this.flatMap(a => if p(a) then Some(a) else None)

import Option.*

def betterMean(ns: List[Double]): Option[Double] =
  if ns.isEmpty then None
  else Some(ns.sum / ns.length)

def variance(ns: List[Double]): Option[Double] =
  betterMean(ns).flatMap { m =>
    betterMean(ns.map(d => math.pow(d - m, 2)))
  }

object Option:
  def sequence[A](as: List[Option[A]]): Option[List[A]] =
    as.foldRight(Some(Nil))((oa, ol) => map2(oa, ol)(_ :: _))


case class Employee(
    name: String,
    department: String,
    manager: Option[Employee]
)

def lookupByName(name: String): Option[Employee] =
  name match
    case "Joe" =>
      Some(Employee("Joe", "SomeDepartment", None))

val joeDeparment: Option[String] =
  lookupByName("Joe").map(_.department)

def lift[A, B](f: A => B): Option[A] => Option[B] =
  _.map(f)

val abs0 = lift(math.abs)

abs0(Some(-3))
abs0(None)

import scala.util.Try

def toIntOption(s: String): Option[Int] =
  try Some(s.toInt)
  catch case _ => None

toIntOption("sajt")
toIntOption("123")

case class InsuranceRateFormDTO(
    age: String,
    numberOfSpeedingTickets: String
)

case class InsuranceRateForm(
    age: Int,
    numberOfSpeedingTickets: Int
)

def parseInsuranceRateForm(
    form: InsuranceRateFormDTO
): Option[InsuranceRateForm] = for
  age <- toIntOption(form.age)
  numOfTickets <- toIntOption(form.numberOfSpeedingTickets)
yield InsuranceRateForm(age, numOfTickets)

def insuranceRateQuote(
    age: Int,
    numberOfSpeedingTickets: Int
): Double = age * numberOfSpeedingTickets

val dto = InsuranceRateFormDTO("12", "23")

parseInsuranceRateForm(dto)
  .map(form =>
    insuranceRateQuote(
      form.age,
      form.numberOfSpeedingTickets
    )
  )

def map2[A, B, C](a: Option[A], b: Option[B])(
    f: (A, B) => C
): Option[C] =
  a.flatMap(a => b.map(b => f(a, b)))

map2(Some(1), None: Option[Int])(_ + _)
map2(None: Option[Int], Some(3))(_ + _)
map2(Some(1), Some(3))(_ + _)

sequence(List(Some(3), Some(4)))
