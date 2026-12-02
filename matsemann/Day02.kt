package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*



fun day02_1(lines: List<String>): Any {
    val waypoints = "roygbv".toList().withIndex().associate { it.value to it.index }

    return lines.first().toList().fold(0 to 0) {
            (loc, totalDst), c ->
            val newLoc = waypoints[c]!!
            val dst = newLoc - loc + (if (newLoc <= loc)  6 else 0)
            newLoc to totalDst + dst
    }.second
}


fun day02_2(lines: List<String>): Any {
    val waypoints = "roygbv".toList().withIndex().associate { it.value to it.index }

    // Count occurences of each letter in the program
    val instructions = lines.first().toList().groupingBy { it }.eachCount().toMutableMap()
    var loc = 0
    var total = 0
    while (instructions.values.any { it > 0 }) {
        fun dst(loc: Int, waypoint: Char): Int {
            val newLoc = waypoints[waypoint]!!
            return newLoc - loc + (if (newLoc <= loc)  6 else 0)
        }
        // Always select the one maximizing travel, subtract it
        instructions.filter { it.value > 0 }.maxBy { dst(loc, it.key) }.let {
            total += dst(loc, it.key)
            loc = waypoints[it.key]!!
            instructions[it.key] = it.value - 1
        }
    }

    return total
}

fun main() {

//    run("1", fileName = "day02_ex.txt", func = ::day02_1)
    run("2", fileName = "day02_ex.txt", func = ::day02_2)


//    run("1", fileName = "day02.txt", func = ::day02_1)
    run("2", fileName = "day02.txt", func = ::day02_2)
}
