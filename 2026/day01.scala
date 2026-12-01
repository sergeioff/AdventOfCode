package `2026`.day01

import reader.readFromConsole

@main def part1() =
  println(pipeline(readAndParseIds, 3)(using Ordering.Int.reverse))

@main def part2() =
  println(pipeline(readAndParseIds, 3))

def readAndParseIds: Seq[Long] = readFromConsole.get.map(_.toLong)

def pipeline(ids: Seq[Long], numberOfElements: Int)(using Ordering[Int]) =
  ids
    .groupMapReduce(identity)(_ => 1)(_ + _)
    .toSeq
    .sortBy(_._2)
    .take(numberOfElements)
    .map(_._1)
    .reduce(_ * _)
