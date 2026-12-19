package termi.bench

import scala.collection.mutable

final case class Stats(size: Int, min: Double, median: Double, p95: Double)

object Stats {
  def apply(values: Iterable[Double]): Stats = {
    val sorted = values.toVector.sorted
    val n = sorted.length
    require(n > 0)
    val median = (sorted((n - 1) / 2) + sorted(n / 2)) / 2
    Stats(n, sorted.head, median, sorted(math.ceil(n * 0.95).toInt - 1))
  }

  def alternate[A](values: Seq[A], run: Int): Seq[A] =
    if (run % 2 == 0) values else values.reverse
}

final class Measurements {
  private val data =
    mutable.LinkedHashMap.empty[String, mutable.ArrayBuffer[Double]]
  def add(metric: String, value: Double): Unit =
    data.getOrElseUpdate(metric, mutable.ArrayBuffer.empty) += value
  def count(metric: String): Int = data.get(metric).fold(0)(_.size)
  def results: Iterator[(String, Stats)] =
    data.iterator.map((name, values) => name -> Stats(values))
}
