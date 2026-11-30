package com.matsemann.adventofcode2025

import com.matsemann.adventofcode2025.utils.*
import com.matsemann.adventofcode2025.utils.IntVec.Companion.toIntVec
import kotlin.math.abs


fun day09_1(lines: List<String>): Any {
    return lines.map {
        it.toIntVec()
    }.combinations(2).maxOf { (a, b) ->
        (abs(a.x - b.x).toLong() + 1) * (abs(a.y - b.y).toLong() + 1)
    }
}


fun day09_2(lines: List<String>): Any {
    return 2
}

fun main() {

    run("1", fileName = "day09_ex.txt", func = ::day09_1)
//    run("2", fileName = "day09_ex.txt", func = ::day09_2)


    run("1", fileName = "day09.txt", func = ::day09_1)
//    run("2", fileName = "day09.txt", func = ::day09_2)
}
