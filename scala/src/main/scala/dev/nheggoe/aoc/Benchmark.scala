package dev.nheggoe.aoc

object Benchmark {

  final case class Stats(
      minMicros: Double,
      avgMicros: Double,
      maxMicros: Double
  ) {
    override def toString: String =
      f"min=$minMicros%.2f µs, avg=$avgMicros%.2f µs, max=$maxMicros%.2f µs"
  }

  def run(runs: Int = 64, warmupMs: Int = 4096)(block: => Any): Stats = {
    val start = System.nanoTime()
    while (System.nanoTime() - start) / 1e6 < warmupMs do {
      val _ = block
    }

    val times = (1 `to` runs).map { _ =>
      val t0 = System.nanoTime()
      val _ = block
      (System.nanoTime() - t0) / 1e3
    }

    Stats(times.min, times.sum / runs, times.max)
  }

}
