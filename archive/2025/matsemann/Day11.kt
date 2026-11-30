package com.matsemann.adventofcode2025

import com.matsemann.adventofcode2025.utils.*


data class Node(val name: String, val neighbors: List<String>)

fun day11_1(lines: List<String>): Any {
    val nodes = lines.map { line ->
        line.split(" ").let { Node(it[0].dropLast(1), it.drop(1)) }
    }

    fun dfs(nodeName: String): Int {
        if (nodeName == "out") return 1
        val node = nodes.first { it.name == nodeName }
        return node.neighbors.sumOf { n ->
            dfs(n)
        }
    }

    return dfs("you")
}


fun day11_2(lines: List<String>): Any {
    val nodes = lines.map { line ->
        line.split(" ").let { Node(it[0].dropLast(1), it.drop(1)) }
    }

    // Memoized dfs, using "have we seen all we need yet" as part of the key,
    // but otherwise not caring about the path
    val dfs = Cached<Pair<String, List<String>>, Long> { (nodeName, required) ->
        if (nodeName == "out") {
            return@Cached if (required.isEmpty()) 1L else 0L
        }
        val remainingRequired = required.filter { it != nodeName }

        val node = nodes.first { it.name == nodeName }
        node.neighbors.sumOf { n ->
            this(n to remainingRequired)
        }
    }

    return dfs("svr" to listOf("dac", "fft"))
}

fun main() {

//    run("1", fileName = "day11_ex.txt", func = ::day11_1)
    run("2", fileName = "day11_ex.txt", func = ::day11_2)


//    run("1", fileName = "day11.txt", func = ::day11_1)
    run("2", fileName = "day11.txt", func = ::day11_2)
}
