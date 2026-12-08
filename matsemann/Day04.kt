package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*


fun day04_1(lines: List<String>): Any {

    fun test(line: String, pattern: String): Boolean {
        val mul = (line.length / pattern.length) + 1
        val repeated = pattern.repeat(mul)
        return repeated.zip(line).all { (p, l) -> l == '?' || p == l }
    }

    return lines.sumOf { line ->
        // build all possible patterns
        val patterns = line.map {
            if (it == '?') {
                listOf('r', 'o', 'y', 'g', 'b', 'v')
            } else {
                listOf(it)
            }
        }

        for (i in 1..line.length) {
            val patternsToCheck = patterns.take(i)
            // check if any matches, this will blow up..
            val match = cartesian(patternsToCheck).any { pattern ->
                test(line, pattern.joinToString(""))
            }
            if (match) return@sumOf i
        }
        throw IllegalStateException("no match found") // can't happen
    }
}


fun day04_2(lines: List<String>): Any {
    return lines.joinToString(separator = "").let { line ->
        // for each pattern length
        (1..line.length).first { length ->
            // check if for all positions a solution can exist
            (0 until length).all { position ->
                // aka if for that interval in the full string, see if there's only the same letter or ?
                // so length=2, pos=1
                // rgbrgbrgbr
                //  ^ ^ ^ ^ ^ = grbg, a pattern of two can never work
                val occurrences =
                    line.toList().chunked(length).filter { it.size > position }.map { it[position] }.toSet()
                occurrences.size == 1 || occurrences.contains('?') && occurrences.size == 2
            }
        }
    }

}

fun main() {

//    run("1", fileName = "day04_ex.txt", func = ::day04_1)
    run("2", fileName = "day04_ex.txt", func = ::day04_2)


//    run("1", fileName = "day04.txt", func = ::day04_1)
    run("2", fileName = "day04.txt", func = ::day04_2)
}
