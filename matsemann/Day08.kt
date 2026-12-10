package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*


fun day08_1(lines: List<String>): Any {

    val seed = lines[0].split(" ").last()
    val start = lines[1].firstInt()
    val length = lines[2].firstInt()

    var pwd = seed
    var i = 1

    while (pwd.length < start + length) {
        pwd += pwd.drop(i - 1).take(i).reversed()
        i++
    }

    return pwd.drop(start - 1).take(length)
}


fun day08_1_functional(lines: List<String>): Any {
    val seed = lines[0].split(" ").last()
    val start = lines[1].firstInt()
    val length = lines[2].firstInt()

    return infiniteSequence(1)
        .runningFold(seed) { pwd, i ->
            pwd + pwd.drop(i - 1).take(i).reversed()
        }
        .first { it.length >= start + length }
        .drop(start - 1).take(length)
}


fun day08_2(lines: List<String>): Any {
    return 2
}

fun main() {

    run("1", fileName = "day08_ex.txt", func = ::day08_1)
    run("1", fileName = "day08_ex.txt", func = ::day08_1_functional)
//    run("2", fileName = "day08_ex.txt", func = ::day08_2)


    run("1", fileName = "day08.txt", func = ::day08_1)
//    run("2", fileName = "day08.txt", func = ::day08_2)
}
