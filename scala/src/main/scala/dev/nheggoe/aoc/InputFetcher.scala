package dev.nheggoe.aoc

import sttp.client4.quick.*

into opaque type Input = String

object Input:
  extension (i: Input) def value: String = i

  given Conversion[String, Input] = s => s

final class InputUnavailable(reason: String) extends Exception(reason)

object InputFetcher {

  private val dotEnv = os.pwd / os.up / ".env"

  def fetchInput(using date: Date): Input `throws` InputUnavailable = {
    val cacheFile = date.cacheFile

    if os.exists(cacheFile)
    then os.read(cacheFile)
    else
      val input = fetchFromInternet(date)
      println("Fetched puzzle input from internet")
      os.write(cacheFile, input, createFolders = true)
      input
  }

  extension (date: Date)
    private def cacheFile: os.Path =
      val Date(year, day) = date
      os.pwd / "cache" / year.value.toString / f"day${day.value}%02d.txt"

  private def fetchFromInternet(date: Date): String `throws` InputUnavailable = {
    val Date(year, day) = date
    val response = quickRequest
      .get(uri"https://adventofcode.com/${year.value}/day/${day.value}/input")
      .cookie("session", sessionToken)
      .send()

    // Error pages come back as a normal body, which must never reach the cache.
    if response.code.isSuccess then response.body.stripLineEnd
    else
      throw InputUnavailable(
        s"adventofcode.com answered ${response.code} for ${year.value} day ${day.value}: " +
          s"the puzzle is not unlocked yet, or SESSION_TOKEN in $dotEnv needs refreshing"
      )
  }

  private def sessionToken: String `throws` InputUnavailable = {
    if !os.exists(dotEnv) then throw InputUnavailable(s"$dotEnv not found")

    os.read
      .lines(dotEnv)
      .collectFirst {
        case s"$key=$value" if key.trim == "SESSION_TOKEN" => value.trim
      }
      .getOrElse(throw InputUnavailable(s"SESSION_TOKEN not found in $dotEnv"))
  }
}
