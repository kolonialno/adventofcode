package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*


fun day01_1(lines: List<String>): Any {
    return lines.ints()
        .groupingBy { it }
        .eachCount()
        .toList()
        .sortedByDescending { it.second }
        .take(3)
        .fold(1) { acc, pair -> acc * pair.first }
}


fun day01_2(lines: List<String>): Any {
    return lines.ints()
        .groupingBy { it }
        .eachCount()
        .toList()
        .sortedBy { it.second }
        .take(3)
        .fold(1) { acc, pair -> acc * pair.first }
}

fun main() {

//    run("1", fileName = "day01_ex.txt", func = ::day01_1)
    run("2", fileName = "day01_ex.txt", func = ::day01_2)


//    run("1", fileName = "day01.txt", func = ::day01_1)
    run("2", fileName = "day01.txt", func = ::day01_2)
}
