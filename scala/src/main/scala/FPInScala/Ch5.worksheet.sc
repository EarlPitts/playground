def f(x: Int) = 4
def g(x: => Int) = 4

g(throw new RuntimeException())

val x = () => throw new RuntimeException()

def y = throw new RuntimeException()

// val z = throw new RuntimeException()

def iff[A](cond: Boolean)(t: => A)(f: => A) = cond match
  case true  => t
  case false => f

enum LazyList[+A]:
  case Empty
  case Cons(a: () => A, t: () => LazyList[A])

  import LazyList.*

  def force: List[A] = this match
    case Empty        => Nil
    case Cons(hd, tl) => hd() :: tl().force

  def headOption: Option[A] = this match
    case Empty       => None
    case Cons(hd, _) => Some(hd())

  def drop(n: Int): LazyList[A] = this match
    case Empty => Empty
    case Cons(hd, tl) =>
      if n == 0
      then Cons(hd, tl)
      else tl().drop(n - 1)

  def take(n: Int): LazyList[A] = this match
    case Empty => Empty
    case Cons(hd, tl) =>
      if n == 0
      then Empty
      else Cons(hd, () => tl().take(n-1))

  def takeWhile(p: A => Boolean): LazyList[A] = this match
    case Cons(hd, tl) if p(hd()) => cons(hd(), tl().takeWhile(p))
    case _ => empty

object LazyList:
  def cons[A](hd: => A, tl: => LazyList[A]): LazyList[A] =
    lazy val head = hd
    lazy val tail = tl
    Cons(() => head, () => tail)

  def empty = Empty

  def apply[A](as: A*): LazyList[A] =
    if as.isEmpty
    then empty
    else cons(as.head, apply(as.tail*))

val l = LazyList(1, 2, 3, 4, 5)
l.force

l.headOption

l.drop(3).force
l.take(3).force
l.takeWhile(_ <= 3).force
