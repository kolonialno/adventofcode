package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*
import com.matsemann.adventofcode2026.utils.IntVec.Companion.allWithinBounds
import com.matsemann.adventofcode2026.utils.IntVec.Companion.showAsGrid
import kotlin.math.sqrt


fun day06_1(lines: List<String>): Any {

    val lights = mutableMapOf<Int, Set<Int>>()

    lines.forEach { line ->
        line.split("-").let { (start, end) ->
            val light1 = start.toInt()
            end.allInts().forEach { light2 ->
                lights.merge(light1, setOf(light2), Set<Int>::plus)
                lights.merge(light2, setOf(light1), Set<Int>::plus)
            }
        }
    }


    val grid = mutableMapOf<IntVec, Int>()
    val assignedLights = mutableSetOf<Int>()
    val width = sqrt(lights.size.toDouble()).toInt()
    val bounds = IntVec(width - 1, width -1 )

    // assign an arbitrary light with 2 neighbors in the top left corner
    val start = lights.entries.filter { it.value.size == 2 }.last()
    grid[IntVec.zero] = start.key
    assignedLights.add(start.key)

    // works by filling out the grid stepwise, based on the amount of neighbors a light has
    // like, if we're at one of the sides, we have 3 neighbors. Two on the sides, one towards the middle.
    // Of the lights this light is linked to, we then know the one towards the middle is the light of the linked lights
    // that itself has 4 neighbors. While the other two has 3 neighbors each. (And of those, 1 is already placed, so
    // we can also place the remaining one). Doing this iteratively fills the grid.
    bounds.allWithinBounds().forEach {loc ->
        val light = grid[loc]!!
        val neighborLocs = loc.neighbors(bounds)
        val neighbors = lights[light]!!
        neighborLocs.filter { it !in grid}.forEach { neighborLoc ->
            val locationNeighborsCount = neighborLoc.neighbors(bounds).count()
            val toAssign = neighbors.map { it to lights[it]!! }.filter { it.second.size == locationNeighborsCount }.filter { it.first !in assignedLights }.first()
            grid[neighborLoc] = toAssign.first
            assignedLights.add(toAssign.first)
            println(bounds.showAsGrid { grid[it]?.toString()[0] ?: '.' })
            println()
        }
    }

    // Print stuff for part 2
    grid.filter { it.value in setOf(1, 2, 3, 2026) }.forEach { println(it)  }

    return grid[IntVec(bounds.x / 2, bounds.y / 2)]!!
}



fun day06_2(lines: List<String>): Any {
    // From output above
    /*
    IntVec(x=31, y=4)=3
    IntVec(x=36, y=13)=1
    IntVec(x=27, y=25)=2026
    IntVec(x=7, y=31)=2
     */
    val vec1 = IntVec(36,13)
    val res1 = IntVec(47,30)

    val vec2 = IntVec(7,31)
    val vec3 = IntVec(31, 4)
    val vec2026 = IntVec(27, 25)

    fun transform(a: IntVec): IntVec {
        // Just try all 8 combinations of rotations+flips manually until one matches both for 2 and 3..
        return a.let { IntVec(-it.x, it.y)}.rotateClockwise().rotateClockwise().rotateClockwise()
    }
    val trans = res1 - transform(vec1)
    listOf(transform(vec1) + trans, transform(vec2) + trans, transform(vec3) + trans, transform(vec2026) + trans)


    return 2
}

fun main() {

//    run("1", fileName = "day06_ex.txt", func = ::day06_1)
//    run("2", fileName = "day06_ex.txt", func = ::day06_2)


    run("1", fileName = "day06.txt", func = ::day06_1)
//    run("2", fileName = "day06.txt", func = ::day06_2)
}
