import scala.concurrent._
import scala.concurrent.duration._

object Lab2Variant8FP {

  def count[T](data: Seq[Double],
               pred: T => Boolean,
               threadsNumber: Int): Int = {

    val n = data.length
    if (n < 2 || threadsNumber <= 0) return 0

    val executor = java.util.concurrent.Executors.newFixedThreadPool(threadsNumber)
    implicit val ec: ExecutionContext = ExecutionContext.fromExecutorService(executor)

    try {
      val chunkSize = math.ceil(n.toDouble / threadsNumber).toInt
      val ranges = (0 until n by chunkSize).map { start =>
        val end = (start + chunkSize) min n
        start until end
      }

      def countInRange(range: Range): Int =
        range.foldLeft(0) { (acc, i) =>
          val countForI =
            ((i + 1) until n).foldLeft(0) { (innerAcc, j) =>
              val pair = (data(i), data(j)).asInstanceOf[T]
              if (pred(pair)) innerAcc + 1 else innerAcc
            }
          acc + countForI
        }

      val futures = ranges.map(range => Future(countInRange(range)))
      val aggregated = Future.sequence(futures).map(_.sum)

      Await.result(aggregated, Duration.Inf)
    } finally executor.shutdown()
  }

  def main(args: Array[String]): Unit = {
    val data = Seq(1.0, 2.0, 3.0, 4.0)

    val pred: ((Double, Double)) => Boolean = {
      case (a, b) => a + b > 4
    }

    val result = count(data, pred, 4)
    println(s"Количество пар, удовлетворяющих предикату: $result")
  }
}