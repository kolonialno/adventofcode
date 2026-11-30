package com.matsemann.adventofcode2025

import com.matsemann.adventofcode2025.utils.*
import kotlin.math.min


fun day10_1(lines: List<String>): Any {
    fun pushButtons(
        patternToMatch: List<Boolean>, pattern: List<Boolean>, buttons: List<List<Int>>, numPushes: Int
    ): Int {
        if (buttons.isEmpty()) {
            return if (patternToMatch == pattern) numPushes
            else Int.MAX_VALUE
        }
        // what happens if we push?
        val button = buttons.first()
        val newPattern = pattern.mapIndexed { i, c ->
            if (i in button) !c else c
        }

        return min(
            // push
            pushButtons(patternToMatch, newPattern, buttons.drop(1), numPushes + 1),
            // don't push
            pushButtons(patternToMatch, pattern, buttons.drop(1), numPushes),
        )
    }

    return lines.map { line ->
        line.split("]", "{").let { (a, b, c) ->
            a.drop(1).map { it == '#' } to b.split("(").mapNotNull { it.allInts().takeIf { it.isNotEmpty() } }
        }
    }.map { (pattern, buttons) ->
        pushButtons(pattern, List(pattern.size) { false }, buttons, 0)
    }.sum()
}


fun day10_2(lines: List<String>): Any {
    // This work but will probably never finish ^^

    fun pushButtons(
        patternToMatch: List<Int>, pattern: List<Int>, buttons: List<List<Int>>, numPushes: Int
    ): Int {
        if (buttons.isEmpty()) {
            return if (patternToMatch == pattern) numPushes
            else Int.MAX_VALUE
        }

        val button = buttons.first()
        val remaining = pattern.zip(patternToMatch).map { (a, b) -> b - a }
        val maxPushes = button.minOf { remaining[it] }

        return (0..maxPushes).minOfOrNull { pushTimes ->
            val newPattern = pattern.mapIndexed { i, c ->
                if (i in button) c + pushTimes else c
            }
            pushButtons(patternToMatch, newPattern, buttons.drop(1), numPushes + pushTimes)
        } ?: Int.MAX_VALUE
    }

    return lines.map { line ->
        line.split("]", "{").let { (a, b, c) ->
            c.allInts() to b.split("(").mapNotNull { it.allInts().takeIf { it.isNotEmpty() } }
        }
    }.map { (pattern, buttons) ->
        pushButtons(pattern, List(pattern.size) { 0 }, buttons, 0)
    }.println().sum()
}

fun main() {

//    run("1", fileName = "day10_ex.txt", func = ::day10_1)
    run("2", fileName = "day10_ex.txt", func = ::day10_2)


//    run("1", fileName = "day10.txt", func = ::day10_1)
    run("2", fileName = "day10.txt", func = ::day10_2)
}
