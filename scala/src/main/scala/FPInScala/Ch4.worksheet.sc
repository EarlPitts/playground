
def failingFn(i: Int): Int =
  val y: Int = throw Exception("fail!")
  try
    val x = 42 + 5
    x + y
  catch
    case e: Exception => 43

def mean(ns: List[Double]): Double =
  require(ns.nonEmpty)
  ns.sum / ns.size
