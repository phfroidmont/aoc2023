package aoc
package day09

import scala.annotation.tailrec

val dayNumber = "09"

@main def part1: Unit =
  println(part1(loadInput(dayNumber)))

@main def part2: Unit =
  println(part2(loadInput(dayNumber)))

@tailrec def generateDifferences(acc: Array[Array[Long]]): Array[Array[Long]] =
  if acc.last.forall(_ == 0) then acc
  else
    generateDifferences(
      acc.appended(
        acc.last.sliding(2).map { case Array(l, r) => r - l }.toArray
      )
    )

def part1(input: String): String =
  val readings = input.split('\n').map(_.split(' ').map(_.toLong))
  def findNextValue(history: Array[Long]): Long =
    generateDifferences(Array(history)).map(_.last).sum
  readings.map(findNextValue).sum.toString

def part2(input: String): String =
  val readings = input.split('\n').map(_.split(' ').map(_.toLong))
  def findPreviousValue(history: Array[Long]): Long =
    generateDifferences(Array(history))
      .map(_.head)
      .reduceRight((v, acc) => v - acc)
  readings.map(findPreviousValue).sum.toString
