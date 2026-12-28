object MyProgram:
  def abs(x: Int): Int =
    if x < 0 then -x
    else x

  def factorial(n: Int): Long =
    def go(n: Int, acc: Long): Long =
      if n <= 0
      then acc
      else go(n - 1, acc * n)
    go(n, 1L)

  def factorial2(n: Int): Int =
    if n <= 0
    then 1
    else n * factorial2(n - 1)

  def fib(n: Int): Long =
    if n == 0 || n == 1
    then 1
    else fib(n - 1) + fib(n - 2)

  def fib2(n: Int): Long =
    @annotation.tailrec
    def go(n: Int, acc1: Long, acc2: Long): Long =
      if n == 0
      then acc1
      else go(n - 1, acc1 + acc2, acc1)
    go(n, 1, 0)

  private def formatResult(
      name: String,
      n: Int,
      f: Int => Long
  ): String =
    s"The $name of $n is ${f(n)}"

  def printFact(): Unit =
    println(formatResult("factorial", 7, factorial))

  def printAbs(): Unit =
    println(formatResult("absolute value", -42, abs))

// MyProgram.printAbs()
// MyProgram.printFact()
//
MyProgram.factorial(7)
MyProgram.factorial2(7)

// MyProgram.fib(51)
// MyProgram.fib2(60)
List.tabulate(5)(MyProgram.fib2)

def findFirst[A](
    as: List[A],
    p: A => Boolean
): Option[Int] =
  @annotation.tailrec
  def go(as: List[A], idx: Int): Option[Int] =
    as match
      case Nil => None
      case a :: as =>
        if p(a) then Some(idx) else go(as, idx + 1)
  go(as, 0)

findFirst(List('a', 'b', 'c', 'd'), (_ == 'b'))

def isSorted[A](
    as: List[A],
    gt: (A, A) => Boolean
): Boolean =
  as match
    case a1 :: a2 :: as =>
      if gt(a2, a1) then isSorted(a2 :: as, gt) else false
    case _ => true

isSorted(List(1, 2, 3), _ > _)
isSorted(List(1, 2, 1), _ > _)
isSorted(List(3, 2, 1), _ < _)
isSorted(List(1, 2, 3), _ < _)

def partial1[A, B, C](f: (A, B) => C, a: A): B => C =
  f(a, _)

def add(x: Int, y: Int): Int = x + y
val add1 = partial1(add, 1)

add1(2)

def curry[A, B, C](f: (A, B) => C): A => B => C = a =>
  b => f(a, b)

curry(add)(2)(3)

def uncurry[A, B, C](f: A => B => C): (A, B) => C =
  (a, b) => f(a)(b)

uncurry(curry(add))(2, 3)

def compose[A, B, C](f: B => C, g: A => B): A => C =
  a => f(g(a))

compose(add1, add1)(2)
