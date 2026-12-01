package aoc2026

import scala.io.Source
object Day01 extends App {
    println("Day01")
    val test = Source.fromInputStream(this.getClass.getResourceAsStream("day01.txt")).getLines().toList
    //val real = aocutils.getFromAOC(2026,1).split("\n").toList

    def part1 (lines: List[String]): Long = {
        lines.map(l => l.toLong).groupBy(identity).view.mapValues(_.size).toList.sortBy(_._2)
            .reverse.take(3).map(_._1).product
    }

    def part2 (lines: List[String]) = {
        lines.map(l => l.toLong).groupBy(identity).view.mapValues(_.size).toList.sortBy(_._2)
            .take(3).map(_._1).product    
    }
    if (part1(test).equals(-186276L)) {
        var real = aocutils.getFromAOC(2026,1).split("\n").toList
        println(part1(real));
    }
    if (part2(test).equals(193050L)) {
        var real = aocutils.getFromAOC(2026,1).split("\n").toList
        println("day 02:" + part2(real));
    }





}
