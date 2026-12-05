package aoc2026

object Day04 {
    def unique(l: List[Char]):Boolean = {
        //println(s"l: $l, distinct: ${l.distinct}, filterNot: ${l.distinct.filterNot(_ == '?')}, size: ${l.distinct.filterNot(_ == '?').size}")
        (l.distinct.filterNot(_ == '?').size) <= 1
    }


    def part1(code: String): Option[Int] = {

        (1 to code.size).collectFirst {
            case i if (0 until i).forall(j =>
                unique(code.drop(j).sliding(1, i).mkString.toList)) => i
        }    
    }
    

    @main def runDay04(): Unit = {
        println("Day04")
        val tests = Map(
            "rgbrgbrgbr" -> 3
            , "?rv" -> 2
            , "o??v???y" -> 5
            , "??bg?v??" -> 4
            , "??b?????" -> 1
            , "???" -> 1
    )

        val tests2 = Map()

        var lines = List[String]()  
        if (tests.forall((code, expected) => 
            part1(code) match {
                case Some(i) => i == expected
                case None => false
            })) {
            println("All tests passed!")
            val real = aocutils.getFromAOC(2026,4).trim()
            lines = real.split("\n").toList
            // part1 always finds a period (at worst the full length), so None counts as 0
            val total = lines.flatMap(part1).sum
            println(s"lines: ${lines.size}, without result: ${lines.count(part1(_).isEmpty)}")
            println("day 04 a:" + total)
            println("day 04 b:" + part1(lines.mkString).get);
            } else {
            println("Some tests failed.")
            }
    }
}

