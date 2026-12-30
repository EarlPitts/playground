import scala.util.control.NonFatal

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
    as.foldRight(Some(Nil))((oa, ol) =>
      map2(oa, ol)(_ :: _)
    )

  def traverse[A, B](
      as: List[Option[A]]
  )(f: A => B): Option[List[B]] =
    as.foldRight(Some(Nil))((oa, ol) =>
      map2(oa, ol)((a, l) => f(a) :: l)
    )

  def sequence2[A](as: List[Option[A]]): Option[List[A]] =
    traverse(as)(identity)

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

def map22[A, B, C](oa: Option[A], ob: Option[B])(
    f: (A, B) => C
): Option[C] = for
  a <- oa
  b <- ob
yield f(a, b)

map2(Some(1), None: Option[Int])(_ + _)
map2(None: Option[Int], Some(3))(_ + _)
map2(Some(1), Some(3))(_ + _)

sequence(List(Some(3), Some(4)))

enum Either[+E, +A]:
  case Left(value: E)
  case Right(value: A)

  def map[B](f: A => B): Either[E, B] = this match
    case Left(e)  => Left(e)
    case Right(a) => Right(f(a))

  def flatMap[EE >: E, B](
      f: A => Either[EE, B]
  ): Either[EE, B] = this match
    case Left(e)  => Left(e)
    case Right(a) => f(a)

  def orElse[EE >: E, B >: A](
      b: Either[EE, B]
  ): Either[EE, B] = this match
    case Left(_)  => b
    case Right(a) => Right(a)

  def map2[EE >: E, B, C](b: Either[EE, B])(
      f: (A, B) => C
  ): Either[EE, C] =
    this.flatMap(a => b.map(b => f(a, b)))

object Either:
  def sequence[E, A](
      as: List[Either[E, A]]
  ): Either[E, List[A]] =
    traverse(as)(identity)

  def traverse[E, A, B](
      as: List[A]
  )(f: A => Either[E, B]): Either[E, List[B]] =
    as.foldRight(Right(Nil))((a, b) => f(a).map2(b)(_ :: _))

  def catchNonFatal[A](a: => A): Either[Throwable, A] =
    try Right(a)
    catch case NonFatal(e) => Left(e)

import Either.*

def safeDiv(n: Int, m: Int): Either[Throwable, Int] =
  try Right(n / m)
  catch case e => Left(e)

safeDiv(1, 3)

catchNonFatal(3 / 0)

Either.sequence(List(Left("a"), Left("b"), Right(3)))

Either.traverse(List(2, 3, 4))(x =>
  if x > 3 then Left("too big") else Right(x + 1)
)

case class Name private (value: String)
object Name:
  def apply(name: String): Either[String, Name] =
    if name == "" || name == null
    then Left("Name empty")
    else Right(new Name(name))

case class Age private (value: Int)
object Age:
  def apply(age: Int): Either[String, Age] =
    if age < 0
    then Left("Age out of range")
    else Right(new Age(age))

case class Person(name: Name, age: Age)
object Person:
  def make(name: String, age: Int): Either[String, Person] =
    Name(name).map2(Age(age))(Person.apply)

  def makeBoth(
      name: String,
      age: Int
  ): Either[String, Person] =
    Name(name).map2(Age(age))(Person.apply)

Person.make("Pal", -1)
Person.makeBoth("", -1)

def parseInsuranceRateForm(
    age: String,
    numOfTickets: String
): Either[Throwable, InsuranceRateForm] =
  for
    age <- Either.catchNonFatal(age.toInt)
    tickets <- Either.catchNonFatal(numOfTickets.toInt)
  yield InsuranceRateForm(age, tickets)

import cats.*
import cats.Semigroup.*

enum Validated[+E, +A]:
  case Valid(get: A)
  case Invalid(errors: E)

  def toEither: Either[E, A] = this match
    case Valid(a)    => Right(a)
    case Invalid(es) => Left(es)

  def map[B](f: A => B): Validated[E, B] = this match
    case Invalid(es) => Invalid(es)
    case Valid(a)    => Valid(f(a))

  def map2[EE >: E: Semigroup, B, C](b: Validated[EE, B])(
      f: (A, B) => C
  ): Validated[EE, C] = (this, b) match
    case (Invalid(es1), Invalid(es2)) =>
      Invalid(combine(es1,es2))
    case (Valid(a), Valid(b)) => Valid(f(a, b))
    case (Invalid(es), _)     => Invalid(es)
    case (_, Invalid(es))     => Invalid(es)

object Validated:
  def fromEither[E, A](e: Either[E, A]): Validated[E, A] =
    e match
      case Right(a) => Valid(a)
      case Left(es) => Invalid(es)

  def traverse[E: Semigroup, A, B](as: List[A])(
      f: A => Validated[E, B]
  ): Validated[E, List[B]] =
    as.foldRight(Valid(Nil))((a, b) =>
      f(a).map2(b)(_ :: _)
    )

  def sequence[E: Semigroup, A](
      as: List[Validated[E, A]]
  ): Validated[E, List[A]] =
    traverse(as)(identity)
