package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*

val ops = listOf("*", "/", "->", "bksp", "oct")

fun day05_1(lines: List<String>): Any {
    return cartesian(3 * lines.first().split(" ").map { btn ->
        (ops.firstOrNull { op -> op in btn } ?: "append") to btn.allInts()
    }).map { presses ->
        presses.fold(0) { acc, (op, nums) ->
            when (op) {
                "append" -> (acc.toString() + nums[0]).toInt()
                "*" -> acc * nums[0]
                "/" -> acc / nums[0]
                "->" -> (acc.toString().replace(nums[0].toString(), nums[1].toString())).toInt()
                "bksp" -> (acc.toString().dropLast(1)).ifEmpty { "0" }.toInt()
                "oct" -> acc.toString(radix = 8).toInt(radix = 10)
                else -> throw IllegalStateException()
            }
        }
    }.distinct().sum()
}


fun day05_2(lines: List<String>): Any {
    val operations = lines.first().split(" ").map { btn ->
        (ops.firstOrNull { op -> op in btn } ?: "append") to btn.allInts()
    }

    val solutions = mutableSetOf<Int>()
    val toCheck = mutableListOf(0)

    while (toCheck.isNotEmpty()) {
        val acc = toCheck.removeFirst()

        // kinda a dfs, but the recursive based attempt 1 got stack overflow
        operations.map { (op, nums) ->
            when (op) {
                "append" -> (acc.toString() + nums[0]).toInt()
                "*" -> acc * nums[0]
                "/" -> acc / nums[0]
                "->" -> (acc.toString().replace(nums[0].toString(), nums[1].toString())).toInt()
                "bksp" -> (acc.toString().dropLast(1)).ifEmpty { "0" }.toInt()
                "oct" -> acc.toString(radix = 8).toInt(radix = 10)
                else -> throw IllegalStateException()
            }
        }.filter { it < 10000 && it !in solutions }.forEach {
            solutions.add(it)
            toCheck += it
        }
    }


    return solutions.sum()
}


fun main() {

//    run("1", fileName = "day05_ex.txt", func = ::day05_1)
    run("2", fileName = "day05_ex.txt", func = ::day05_2)


//    run("1", fileName = "day05.txt", func = ::day05_1)
    run("2", fileName = "day05.txt", func = ::day05_2)
}
