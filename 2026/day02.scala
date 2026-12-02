package `2026`.day02

import reader.readFromConsole
import reader.readFromFile
import java.io.File
import scala.annotation.tailrec
import scala.util.chaining.*

def calculateTotalDistance(waypoints: Seq[Char]): Long =
  val preparedWaypoints = 1 +: convertWaypoints(waypoints)
  preparedWaypoints
    .zip(preparedWaypoints.tail)
    .map(calculateDistance)
    .sum

@main def part1 =
  val input = readFromConsole.get.head
  calculateTotalDistance(input) pipe println

@main def part2 =
  val input = readFromConsole.get.head
  rearrangeChars(input) pipe calculateTotalDistance pipe println

def calculateDistance(current: Int, elToFind: Int): Int =
  if (current < elToFind) elToFind - current
  else 6 - current + elToFind

val charMapping = Map(
  'r' -> 1,
  'o' -> 2,
  'y' -> 3,
  'g' -> 4,
  'b' -> 5,
  'v' -> 6
)

def convertWaypoints(seq: Seq[Char]): Seq[Int] = seq.map(charMapping)

@tailrec def rearrangeChars(
    chars: Seq[Char],
    currentChar: Char = 'r',
    acc: Seq[Char] = Seq.empty
): Seq[Char] =
  getSameChars(currentChar, chars) match
    case (sameChars, Nil)       => acc :++ sameChars
    case (sameChars, diffChars) =>
      val mostDistantChar = getMostDistantChar(currentChar, diffChars)
      rearrangeChars(diffChars, mostDistantChar, acc :++ sameChars)

def getSameChars(currentChar: Char, chars: Seq[Char]) =
  (chars.filter(_ == currentChar), chars.filterNot(_ == currentChar))

def getMostDistantChar(currentChar: Char, chars: Seq[Char]): Char =
  val distinctChars = chars.distinct
  val convertedCurrentChar = charMapping(currentChar)

  distinctChars
    .map(c => (c, calculateDistance(convertedCurrentChar, charMapping(c))))
    .sortBy(_._2)(using Ordering[Int].reverse)
    .head
    ._1
