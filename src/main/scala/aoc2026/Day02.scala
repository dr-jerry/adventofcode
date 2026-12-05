package aoc2026

object Day02 {
    def calculateDistance(instructions: String, waypoints: String): Int = {
        var distance = 0
        var currentIndex = 0
        var previousWaypoint = waypoints(0)

        instructions.foreach(c => {
            if (c == previousWaypoint) {
                distance += waypoints.size
            } else if (waypoints.indexOf(c) < currentIndex) {
                distance += waypoints.size - currentIndex + waypoints.indexOf(c)
                previousWaypoint = c
                currentIndex = waypoints.indexOf(c)
            } else if (waypoints.indexOf(c) > currentIndex) {
                distance += waypoints.indexOf(c) - currentIndex
                previousWaypoint = c
                currentIndex = waypoints.indexOf(c)
            }
        })
        distance
    }
    def part1(instructions: String, waypoints: String): String = {
        calculateDistance(instructions, waypoints).toString
    }

    // Greedy: staying on the current colour is a full lap (6), the colour just *behind*
    // the current one is 5 away, two behind is 4, ... So use up the current colour,
    // then move to the nearest colour behind it that is still present: r, v, b, g, y, o.
    def part2(instructions: String, waypoints: String): String = {
        val n = waypoints.size
        val counts = instructions.groupBy(identity).view.mapValues(_.size).toMap
        val order = (0 until n).map(k => waypoints((n - k) % n)) // r, v, b, g, y, o
        var pos = 0
        var distance = 0
        for (c <- order if counts.contains(c)) {
            val i = waypoints.indexOf(c)
            val jump = if (i == pos) n else (i - pos + n) % n
            distance += jump + n * (counts(c) - 1)
            pos = i
        }
        distance.toString
    }
     
    @main def runDay02(): Unit = {
        println("Day02")
        val tests = Map(
            "obbvb" -> "16",
            "roygbv" -> "11",
            "vbgyor" -> "30",
            "vvvvvv" -> "35"
        )
        val real2 = "bvbbobyyvvrbbbyvoyrvoyrybrvyrrryrbyyyvbbyvyvyyvbvvrvyyyyvrvyyvvvyoobyovyyyrvoyorbrbvvoobbbrvbbroovvovrrorbyryybbvorbbbyrryrrybvrvrvyrrvyrvbbrrobvrybovvvrrvyrybbroyrvrvovyvbororrbrybvyyvvvoybbvvybrbvvvryyrvrvbrvbybobyroyovroovyvrvbyvbobryvoybvvvoobbbrvbovyobvobyvvvybyrvvbrrbbvyryobboybrovvrvyvvybbvrrvyyvrbvyyvvyvbovobbyyyvyvvbbybrvvyrrbbbbyyyvbbbyvyobybvvvrybrbvbvvyvyobybbvooovvrbvrbrrbvvoborroorvybyvvvvvryvovovoyvbvbyvobrvvyoyvbrrbvvryyybybybvvrbrbvyoyvovrbyvyrrbybyorvybbovyrybvybrvbobvryooyrbbobrybovvvbbvvvbrrrvyvyrrvrrrrryvryvbbrrvbrbrrobrvyybvbovbrbvvrybybbvvbvbbybvoyovrvrvvbrovbrvyovobvvroboyyvyvvyvooboyyryvyvoyvyvobvoorvbybyovvybbyvyryvyvvvrbbvvrryrvyrbvybvbvyvoobvvrvvvyyorovbyvrvrvorovbrrovbyvvrryvyovrovoyyrryyyvoyrvybbvroyyyvvybyvbvovooyvvyybooovvobyoyvyobyovrrbvbbybrbvyybvrvbovvvvvbrvvvvvbrbvvorvvbbbvvboryvvvbvvybovyvbvyrbryyvrvrvryobvbvororvvvrovyyrvybobbvrrobbyrvbbvoyyrbyyrvvryvroybr"
     
        if (tests.forall((instructions, expected) => 
            part1(instructions, "roygbv") == expected)) {
            println("All tests passed!")
            val real = aocutils.getFromAOC(2026,2).trim()
            println("txt is '" + real2 + "'")
            println("equals is " + (real.equals(real2)))
            println("url is '" + real +"'")
            println("day 02 a:" + part1(real, "roygbv"))
        } else {
            println("Some tests failed.")
        }
        val tests2 = Map(
            "rybryb" -> "32",
            "vrvbvg" -> "33",
            "groovyyoyo" -> "55",
            "roygbvroygbvroygbv" -> "103"
        )
        tests2.foreach((instructions, expected) =>
            println(s"part2 $instructions: ${part2(instructions, "roygbv")} (expected $expected)"))
        println("day 02 b:" + part2(real2, "roygbv"))
        println("initial formula: " + ((real2.size) * 6 - 4 - 1) + ", 6n - 5: " + (real2.size * 6 - 5))
    }
}

