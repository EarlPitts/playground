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

  // def headOption: Option[A] = this match
  //   case Empty       => None
  //   case Cons(hd, _) => Some(hd())

  // def tail: LazyList[A] = this match
  //   case Cons(_, tl) => tl()
  //   case _           => empty

  def drop(n: Int): LazyList[A] = this match
    case Empty => Empty
    case Cons(hd, tl) =>
      if n == 0
      then Cons(hd, tl)
      else tl().drop(n - 1)

  def tail: LazyList[A] = this.drop(1)

  // def take(n: Int): LazyList[A] = this match
  //   case Empty => Empty
  //   case Cons(hd, tl) =>
  //     if n == 0
  //     then Empty
  //     else Cons(hd, () => tl().take(n - 1))

  // def takeWhile(p: A => Boolean): LazyList[A] = this match
  //   case Cons(hd, tl) if p(hd()) => cons(hd(), tl().takeWhile(p))
  //   case _ => empty

  // def takeWhile(p: A => Boolean): LazyList[A] =
  //   this.foldRight(empty)((a, b) =>
  //     if p(a)
  //     then cons(a, b)
  //     else empty
  //   )

  def foldRight[B](z: => B)(f: (A, => B) => B): B =
    this match
      case Empty        => z
      case Cons(hd, tl) => f(hd(), tl().foldRight(z)(f))

  def headOption: Option[A] =
    this.foldRight(None)((a, _) => Some(a))

  // def map[B](f: A => B): LazyList[B] =
  //   this.foldRight(empty)((a, b) => cons(f(a), b))

  def filter(p: A => Boolean): LazyList[A] =
    this.foldRight(empty)((a, b) =>
      if p(a) then cons(a, b) else b
    )

  def append[AA >: A](l: => LazyList[AA]): LazyList[AA] =
    this.foldRight(l)(cons)

  def flatMap[B](f: A => LazyList[B]): LazyList[B] =
    this.foldRight(empty)((a, b) => f(a).append(b))

  // def exists(p: A => Boolean): Boolean = this match
  //   case Cons(hd, tl) => p(hd()) || tl().exists(p)
  //   case _ => false

  def exists(p: A => Boolean): Boolean =
    this.foldRight(false)((a, b) => p(a) || b)

  def forAll(p: A => Boolean): Boolean =
    this.foldRight(true)((a, b) => p(a) && b)

  def find(p: A => Boolean): Option[A] =
    this.filter(p).headOption

  // def zipWith[AA >: A](f: (AA, AA) => AA)(
  //     l: LazyList[AA]
  // ): LazyList[AA] = (this, l) match
  //   case (Cons(hd, tl), Cons(hd2, tl2)) =>
  //     cons(f(hd(), hd2()), tl().zipWith(f)(tl2()))
  //   case _ => empty

  def map[B](f: A => B): LazyList[B] =
    unfold(this):
      case Empty        => None
      case Cons(hd, tl) => Some(f(hd()), tl())

  def take(n: Int): LazyList[A] =
    unfold((this, n)):
      case (Cons(hd, tl), n) if n > 0 =>
        Some(hd(), (tl(), n - 1))
      case _ => None

  def takeWhile(p: A => Boolean): LazyList[A] =
    unfold(this):
      case Cons(hd, tl) if p(hd()) => Some(hd(), tl())
      case _                       => None

  def zipWith[AA >: A](f: (AA, AA) => AA)(
      l: LazyList[AA]
  ): LazyList[AA] = unfold((this, l)):
    case (Cons(hd, tl), Cons(hd2, tl2)) =>
      Some(f(hd(), hd2()), (tl(), tl2()))
    case _ => None

  def zipAll[B](
      that: LazyList[B]
  ): LazyList[(Option[A], Option[B])] =
    unfold((this, that)):
      case (Cons(hd, tl), Cons(hd2, tl2)) =>
        Some((Some(hd()), Some(hd2())), (tl(), tl2()))
      case (Cons(hd, tl), Empty) =>
        Some((Some(hd()), None), (tl(), empty))
      case (Empty, Cons(hd, tl)) =>
        Some((None, Some(hd())), (empty, tl()))
      case (Empty, Empty) => None

  def hasSubsequence[AA >: A](l: LazyList[AA]): Boolean =
    tails.exists(_.startsWith(l))

  // def tails: LazyList[LazyList[A]] =
  //   unfold(this):
  //     case Empty           => None
  //     case l @ Cons(_, tl) => Some(l, tl())
  //   .append(LazyList(empty))

  def startsWith[A](prefix: LazyList[A]): Boolean =
    this
      .zipAll(prefix)
      .takeWhile:
        case (_, p) => p.isDefined
      .forAll:
        case (Some(a), Some(b)) => a == b
        case _                  => false

  def scanRight[B](z: B)(
      f: (A, => B) => B
  ): LazyList[B] =
    foldRight(z, LazyList(z)): (a, b0) =>
      lazy val b1 = b0
      val b2 = f(a, b1(0))
      (b2, cons(b2, b1(1)))
    .apply(1)

  def tails = scanRight(empty)(cons)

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

  // def continually[A](a: A): LazyList[A] =
  //   cons(a, continually(a))

  // def from(n: Int): LazyList[Int] =
  //   cons(n, from(n + 1))

  def unfold[A, S](state: S)(
      f: S => Option[(A, S)]
  ): LazyList[A] =
    f(state) match
      case None         => empty
      case Some((a, s)) => cons(a, unfold(s)(f))

  def continually[A](a: A): LazyList[A] =
    unfold(())(_ => Some(a, ()))

  def from(n: Int): LazyList[Int] =
    unfold(n)(n => Some(n, n + 1))

val l = LazyList(1, 2, 3, 4, 5)
l.force

l.headOption
LazyList.empty.headOption

l.drop(3).force
l.take(3).force
l.takeWhile(_ <= 3).force

l.map(_ + 1).force
l.filter(_ % 2 == 0).force

l.flatMap(LazyList(_, 0)).force
l.append(l).force

LazyList.continually(1).take(100).force
LazyList.from(1).take(100).force

def fibs: LazyList[Int] = LazyList.cons(
  0,
  LazyList.cons(1, fibs.zipWith(_ + _)(fibs.tail))
)

l.zipWith(_ + _)(l).take(2).force

val ones = LazyList.continually(1)
ones.zipWith(_ + _)(ones).take(10).force

// fibs.take(10).force

val fibs2: LazyList[Int] =
  def go(current: Int, next: Int): LazyList[Int] =
    LazyList.cons(current, go(next, current + next))
  go(0, 1)

fibs2.take(10).force

val fibsCorecursive =
  LazyList.unfold((0, 1))((curr, next) =>
    Some((curr, (next, curr + next)))
  )

fibsCorecursive.take(10).map(_ + 2).force

l.zipAll(LazyList(7, 8)).force

ones.startsWith(LazyList(1, 1, 1, 1))

l.hasSubsequence(l)
l.tails.map(_.force).force

LazyList(1, 2, 3).scanRight(0)(_ + _).force

l.tails.map(_.force).force
