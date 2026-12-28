enum List[+A]:
  case Nil
  case Cons(head: A, tail: List[A])

object List:
  def apply[A](as: A*): List[A] =
    if as.isEmpty
    then Nil
    else Cons(as.head, apply(as.tail*))

  def sum(ns: List[Int]): Int = ns match
    case Nil         => 0
    case Cons(n, ns) => n + sum(ns)

  def product(ns: List[Int]): Int = ns match
    case Nil         => 1
    case Cons(n, ns) => n * product(ns)

  def tail[A](as: List[A]): List[A] = as match
    case Nil         => Nil
    case Cons(a, as) => as

  def setHead[A](a: A, as: List[A]): List[A] = as match
    case Nil         => Cons(a, Nil)
    case Cons(_, as) => Cons(a, as)

  def drop[A](as: List[A], n: Int): List[A] =
    if n <= 0 then as
    else
      as match
        case Nil         => Nil
        case Cons(_, as) => drop(as, n - 1)

  def dropWhile[A](p: A => Boolean)(as: List[A]): List[A] =
    as match
      case Nil => Nil
      case Cons(a, as) =>
        if p(a) then dropWhile(p)(as) else Cons(a, as)

  def append[A](l1: List[A], l2: List[A]): List[A] =
    l1 match
      case Nil         => l2
      case Cons(a, as) => Cons(a, append(as, l2))

  def init[A](as: List[A]): List[A] = as match
    case Nil          => Nil
    case Cons(a, Nil) => Nil
    case Cons(a, as)  => Cons(a, init(as))

  def foldRight[A, B](
      z: B,
      f: (A, B) => B,
      as: List[A]
  ): B = as match
    case Nil         => z
    case Cons(a, as) => f(a, foldRight(z, f, as))

  def foldLeft[A, B](
      z: B,
      f: (B, A) => B,
      as: List[A]
  ): B =
    @annotation.tailrec
    def go(acc: B, as: List[A]): B = as match
      case Nil         => acc
      case Cons(a, as) => go(f(acc, a), as)
    go(z, as)

  def length[A](as: List[A]): Int =
    foldRight(0, (_, l) => l + 1, as)

  def lengthLeft[A](as: List[A]): Int =
    foldLeft(0, (l, _) => l + 1, as)

  def sumLeft(ns: List[Int]): Int =
    foldLeft[Int, Int](0, _ + _, ns)

  def prodLeft(ns: List[Int]): Int =
    foldLeft[Int, Int](1, _ * _, ns)

  def reverse[A](as: List[A]): List[A] =
    foldLeft[A, List[A]](Nil, (as, a) => Cons(a, as), as)

  def foldLeft2[A, B](
      z: B,
      f: (B, A) => B,
      as: List[A]
  ): B =
    foldRight[A, B](z, flip(f), as)

  def foldRight2[A, B](
      z: B,
      f: (A, B) => B,
      as: List[A]
  ): B =
    foldLeft[A, B](z, flip(f), as)

  def append2[A](l1: List[A], l2: List[A]): List[A] =
    foldRight(l2, (a: A, as) => Cons(a, as), l1)

  def flatten[A](ls: List[List[A]]): List[A] =
    foldRight[List[A], List[A]](Nil, append, ls)

  def add1(l: List[Int]): List[Int] =
    foldRight(Nil, (n: Int, ns) => Cons(n + 1, ns), l)

  def doublesToString(l: List[Double]): List[String] =
    foldRight(
      Nil,
      (n: Double, ns) => Cons(n.toString, ns),
      l
    )

  def map[A, B](l: List[A], f: A => B): List[B] =
    foldRight(Nil, (a: A, as) => Cons(f(a), as), l)

  def filter[A](l: List[A], p: A => Boolean): List[A] =
    foldRight(
      Nil,
      (a: A, as) => if p(a) then Cons(a, as) else as,
      l
    )

  def flatMap[A, B](l: List[A], f: A => List[B]): List[B] =
    flatten(map(l, f))

  def filter2[A](l: List[A], p: A => Boolean): List[A] =
    def f(a: A): List[A] = if p(a) then List(a) else Nil
    flatMap(l, f)

  def zipWithAdd(l1: List[Int], l2: List[Int]): List[Int] =
    (l1, l2) match
      case (Cons(a, as), Cons(b, bs)) =>
        Cons(a + b, zipWithAdd(as, bs))
      case (Nil, _) => Nil
      case (_, Nil) => Nil

  def zipWith[A](
      l1: List[A],
      l2: List[A],
      f: (A, A) => A
  ): List[A] =
    (l1, l2) match
      case (Cons(a, as), Cons(b, bs)) =>
        Cons(f(a, b), zipWith(as, bs, f))
      case (Nil, _) => Nil
      case (_, Nil) => Nil

  def hasSubsequence[A](
      l: List[A],
      originalSub: List[A]
  ): Boolean =
    def go(l: List[A], sub: List[A]): Boolean =
      (l, sub) match
        case (_, Nil) => true
        case (Nil, _) => false
        case (Cons(a, as), Cons(b, bs)) =>
          if a == b
          then go(as, bs)
          else go(as, originalSub)
    go(l, originalSub)

import List.*

def flip[A, B, C](f: (A, B) => C): (B, A) => C =
  (b, a) => f(a, b)

val l = List(1, 2, 3, 4)
val l2 = List(5, 6, 7, 8)

List.sum(l)

tail(l)
setHead(5, l)
drop(l, 2)
dropWhile[Int](_ <= 2)(l)

append(l, l2)

init(l)

foldRight[Int, Int](0, _ + _, l)
foldLeft[Int, Int](0, _ + _, l)

foldRight[Int, Int](1, mult, List(0, 1, 4, 0, 2))

def mult(x: Int, y: => Int): Int =
  if x == 0 then x else x * y

1 + (2 + (3 + (4 + 0)))

((((0 + 1) + 2) + 3) + 4)

lengthLeft(l)
sumLeft(l)
prodLeft(l)

append2(l, l2)
reverse(l)
flatten(List(l, l2))

filter(l, _ % 2 == 0)
filter2(l, _ % 2 == 0)

flatMap(l, n => List(n, n + 1))

zipWithAdd(l, l2)
zipWith(l, l2, _ + _)

l
hasSubsequence(l, List(2, 4))

enum Tree[+A]:
  case Leaf(value: A)
  case Node(l: Tree[A], r: Tree[A])

  def size: Int = this match
    case Leaf(_)    => 1
    case Node(l, r) => 1 + l.size + r.size

  def depth: Int = this match
    case Leaf(_)    => 0
    case Node(l, r) => 1 + l.depth.max(r.depth)

  def map[B](f: A => B): Tree[B] = this match
    case Leaf(a)    => Leaf(f(a))
    case Node(l, r) => Node(l.map(f), r.map(f))

  // Only folds leafs
  def fold[B](z: B, f: (A, B) => B): B = this match
    case Leaf(a)    => f(a, z)
    case Node(l, r) => r.fold(l.fold(z, f), f)

  def size2: Int = fold(0, (_, acc) => acc + 1)

object Tree:
  extension (t: Tree[Int])
    def firstPositive: Int = t match
      case Leaf(v) => v
      case Node(l, r) =>
        val lpos = l.firstPositive
        if lpos >= 0 then lpos else r.firstPositive

  extension (t: Tree[Int])
    def maximum: Int = t match
      case Leaf(v)    => v
      case Node(l, r) => l.maximum.max(r.maximum)

  extension (t: Tree[Int])
    def maximum2: Int =
      t.fold(0, (n, max) => if n > max then n else max)

import Tree.*

val t =
  Node(Node(Leaf(-2), Leaf(9)), Node(Leaf(3), Leaf(8)))

t.firstPositive
t.maximum

t.fold(0, _ + _)
t.size
t.size2
t.maximum2
