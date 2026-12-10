package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*
import com.matsemann.adventofcode2026.utils.IntVec.Companion.toIntVec

sealed interface Location {
    data class At(val loc: IntVec) : Location
    data class From(val from: IntVec, val node: String) : Location
    data class Between(val nodaA: String, val nodeB: String) : Location

}

fun day07_1(lines: List<String>): Any {
    val locations = lines.associate { line ->
        val parts = line.split(" ")
        val loc = when {
            line.contains("between") -> Location.Between(parts[3], parts[5])
            line.contains("from") -> Location.From(parts[2].toIntVec(), parts[4])
            else -> Location.At(parts[3].toIntVec())
        }
        parts[0] to loc
    }.toMutableMap()

    fun find(node: String): IntVec {
        return when (val current = locations[node]!!) {
            is Location.At -> current.loc // we already know it
            is Location.From -> (current.from + find(current.node))
            is Location.Between -> find(current.nodaA).midpoint(find(current.nodeB))
        }
    }

    return find("SHOVEL")
}


fun day07_2(lines: List<String>): Any {
    return 2
}

fun main() {

    run("1", fileName = "day07_ex.txt", func = ::day07_1)
//    run("2", fileName = "day07_ex.txt", func = ::day07_2)


    run("1", fileName = "day07.txt", func = ::day07_1)
//    run("2", fileName = "day07.txt", func = ::day07_2)
}
