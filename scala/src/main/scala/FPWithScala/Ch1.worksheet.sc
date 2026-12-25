import cats.effect._
import cats.effect.std.Console
import cats.effect.Clock
import cats.*

import cats.effect.unsafe.implicits.global

def succ(x: Int, y: Int): Boolean = x + 1 == y

def succ2(x: Int, y: Int): IO[Unit] = for
  t <- Clock[IO].realTime
  z = x + y
  _ <- IO(println(z))
yield ()

succ(1, 2)
succ(3, 2)

succ2(1, 2).unsafeRunSync()

object Math:
  def plus(x: Int)(y: Int): Int = x + y

Math.plus(1)(2)

case class Dog(
    size: Int,
    increaseSize: Int => Dog
):
  override def toString =
    s"A dog with size ${this.size.toString}"

def mkDog: Dog =
  lazy val t: Dog = Dog(0, increaseSizeObj(t))
  t

def increaseSizeObj(d: => Dog)(n: Int): Dog =
  lazy val t: Dog = Dog(d.size + n, increaseSizeObj(t))
  t

mkDog

mkDog
  .increaseSize(3)
  .increaseSize(4)

class Cafe:
  def buyCoffee(cc: CreditCard, p: Payment) =
    val cup = Coffee()
    p.charge(cc, cup.price)
    cup

class CreditCard

class Coffee:
  val price = 2.0

trait Payment:
  def charge(cc: CreditCard, price: Double): Unit

class SimulatedPayment extends Payment:
  var charged = 0.0
  def charge(cc: CreditCard, price: Double): Unit =
    println(s"Carging $price")
    charged = charged + price

val cafe = Cafe()
val cc = CreditCard()
val p = SimulatedPayment()
cafe.buyCoffee(cc, p)
cafe.buyCoffee(cc, p)

p.charged

case class Charge(cc: CreditCard, amount: Double):
  def combine(other: Charge): Charge =
    require(cc == other.cc)
    Charge(cc, amount + other.amount)

class BetterCafe:
  def buyCoffee(cc: CreditCard): (Coffee, Charge) =
    val cup = Coffee()
    val charge = Charge(cc, cup.price)
    (cup, charge)

  def buyCoffees(
      cc: CreditCard,
      n: Int
  ): (List[Coffee], Charge) =
    val purchases = List.fill(n)(buyCoffee(cc))
    val (cups, charges) = purchases.unzip
    (cups, charges.reduce((c1, c2) => c1.combine(c2)))

val bc = BetterCafe()
val (cup1, charge1) = bc.buyCoffee(cc)
val (cup2, charge2) = bc.buyCoffee(cc)

charge1.combine(charge2)
bc.buyCoffees(cc, 3)


def coalesce(charges: List[Charge]): List[Charge] =
  charges
    .groupBy(_.cc)
    .values
    .map(_.reduce(_.combine(_)))
    .toList

coalesce(List(charge1, charge2))
