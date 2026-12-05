package aoc2026

object Day03 {

    def part1(field: List[String]): String = {
        val n = field.size
        (0 until n-1).foldLeft(0){(total, i) => {
            val totalResultotal = total +(0 until n-1).foldLeft(0)((total2, j) => {
                if (field(i)(j) == '#') {
                   total2 + (1 until (n- List(i,j).max)).foldLeft(0){(total3, k)  =>  
                        val result = if (field(i+k)(j) == '#' 
                            &&  field(i)(j+k) == '#' && field(i+k)(j+k) == '#')
                            total3 + 1 
                        else total3
                        println(s"i=$i, j=$j, k=$k, total3=$total3, result=$result")
                        result

                    }
                } else total2
                })
            println(s"i=$i, totalResultotal=$totalResultotal")
            totalResultotal


        }}.toString()
    }

    def part2(field: List[String]): String = {
        println(s"field: \n${field.mkString("\n")}")
        val n = field.size
        (0 until n-1).foldLeft(0){(total, i) => {
            val totalResultotal = total +(0 until n-1).foldLeft(0)((total2, j) => {
                if (field(i)(j) == '#') {
                   // corners: (i,j), (i+xx, j+yy), (i+xx-yy, j+xx+yy), (i-yy, j+xx)
                   // rows:  i+xx <= n-1  and  i-yy >= 0
                   // cols:  j+xx+yy <= n-1
                   total2 + (for { xx <- 1 until n - i
                    yy <- 0 to List(i, n - 1 - j - xx).min } yield {(xx, yy)}).foldLeft(0){(total3, dd)  =>
                        val result = if (field(i+dd._1)(j+dd._2) == '#' 
                            && field(i+dd._1-dd._2)(j+dd._1+dd._2) == '#' 
                            && field(i-dd._2)(j+dd._1) == '#')
                            total3 + 1 
                        else total3
                        //println(s"i=$i, j=$j, dd=$dd, total3=$total3, result=$result")
                        result

                    }
                } else total2
                })
            println(s"i=$i, totalResultotal=$totalResultotal")
            totalResultotal
        }
        }.toString()
    }


    @main def runDay03(): Unit = {
        println("Day03")
        val tests = Map(
            "#..#\n.##.\n.##.\n#..#" -> "2",
            "#.#.#\n.....\n#.#.#\n.....\n#.#.#" -> "5"
        )

        val tests2 = Map(
            "#...#\n.....\n.....\n.....\n#...#" -> "1",
            "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#" -> "6",
            "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#.." -> "6",
            ".#...\n....#\n.....\n#....\n...#." -> "1",
        
            "..#..\n.....\n#...#\n.....\n..#.." -> "1",
            "....#..\n.......\n#......\n.......\n......#\n.......\n..#...." -> "1",
            "#.###\n.##.#\n##.##\n.#.#.\n.##.#" -> "5",
            "#######\n#######\n#######\n#######\n#######\n#######\n#######"-> "196"




        )
        var real = ""     
        if (tests.forall((field, expected) => 
            val res = part1(field.split("\n").toList)
            println(s"field:\n$field\nresult: $res, expected: $expected")
            res == expected)) {
            println("All tests passed!")
            real = aocutils.getFromAOC(2026,3).trim()
            println("day 03:" + part1(real.split("\n").toList));

            if (tests2.forall((field, expected) => 
                val res = part2(field.split("\n").toList)
                println(s"field:\n$field\nresult: $res, expected: $expected")
                res == expected)) {
                println("All tests passed!")
                println("day 03 b:" + part2(real.split("\n").toList));
            } else {
                println("Some tests failed.")
            }
        } else {
            println("Some tests failed.")
        }
    }
}

