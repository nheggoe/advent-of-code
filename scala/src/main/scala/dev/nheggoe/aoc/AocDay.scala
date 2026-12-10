package dev.nheggoe.aoc

import java.util.concurrent.*

opaque type Year = Int

object Year {
  def apply(n: Int): Year = n
  extension (y: Year) def value: Int = y
}

opaque type Day = Int

object Day {
  def apply(n: Int): Day = n
  extension (d: Day) def value: Int = d
}

case class Date(year: Year, day: Day)

// State Monad
final case class St[A, S](run: S -> (value: A, state: S)):
  def map[B](f: A -> B): St[B, S] =
    St: s =>
      val (a, s2) = run(s)
      (f(a), s2)

  def flatMap[B](f: A -> St[B, S]): St[B, S] =
    St: s =>
      val (a, s2) = run(s)
      f(a).run(s2)

/** Base for every solution.
  *
  * Extending `AocDay(n)` makes the day number an ambient `given Day`, fetches the puzzle [[input]]
  * from the package's `given Year` plus that day, and provides a `main` that prints both parts.
  * Subclasses only implement [[partOne]] / [[partTwo]]; pass `--bench` to also time each part.
  */
trait AocDay[A <: Int | Long | BigInt | String](n: Int)(using year: Year) {
  given Date(year, Day(n))
  type Answer = A

  def partOne(using Input): Answer
  def partTwo(using Input): Answer

  final def main(args: Array[String]): Unit =
    try solve(benchmark = args.contains("--bench"))(using InputFetcher.fetchInput)
    catch
      case e: InputUnavailable =>
        Console.err.println(f"[$year Day$n%02d] no input: ${e.getMessage}")
        sys.exit(1)

  private def solve(benchmark: Boolean)(using Input): Unit = {
    report("partOne", benchmark)(partOne)
    report("partTwo", benchmark)(partTwo)
  }

  private def report(label: String, benchmark: Boolean)(ans: => A): Unit = {
    val prefix = f"[$year Day$n%02d.$label] "
    evaluate(ans) match
      case Outcome.Solved(v) =>
        println(prefix + v)
        // Benchmarked outside evaluate: the warm-up alone outlasts the timeout.
        if benchmark then println(prefix + Benchmark.run()(ans))
      case Outcome.TimedOut =>
        println(s"${prefix}timed out (> ${timeoutSeconds}s)")
      case Outcome.Todo => println(s"$prefix???")
  }

  def unreachable: Nothing = sys.error("unreachable")

  // =========== helpers ============

  protected def input(using i: Input): String = i.value
  protected def lines(using i: Input): Vector[String] =
    input.linesIterator.toVector

  extension [T](f: T => T) def iter(n: Int, z: T): T = Iterator.iterate(z)(f).drop(n).next()

  protected def timeoutSeconds: Int = 4

  // `Future.get` redeclared with `throws`: saferExceptions can't see Java's
  // checked exceptions, so calling it directly inside `evaluate`'s try leaves
  // the synthesized `CanThrow` unused and trips -Wunused.
  private def await[A](
      future: Future[A],
      seconds: Int
  ): A `throws` TimeoutException | ExecutionException =
    future.get(seconds, TimeUnit.SECONDS)

  /** Evaluates `x` on the common pool, giving up after [[timeoutSeconds]].
    *
    * A timed-out computation can't be forcibly killed on the JVM (cancellation is cooperative), so
    * it is abandoned: the pool's threads are daemons and never block JVM exit.
    */
  private def evaluate(x: => Any): Outcome =
    try
      Outcome.Solved(
        await(CompletableFuture.supplyAsync(() => x), timeoutSeconds)
      )
    catch
      case _: TimeoutException   => Outcome.TimedOut
      case e: ExecutionException =>
        e.getCause match
          case _: NotImplementedError => Outcome.Todo
          case cause                  => throw cause

  private enum Outcome {
    case Solved(value: Any)
    case TimedOut
    case Todo
  }
}
