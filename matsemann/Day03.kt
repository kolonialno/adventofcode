package com.matsemann.adventofcode2026

import com.matsemann.adventofcode2026.utils.*
import com.matsemann.adventofcode2026.utils.IntVec.Companion.allWithinBounds


fun day03_1(lines: List<String>): Any {
    val (grid, bounds) = lines.toCharGrid()
    val trees = bounds.allWithinBounds().filter { grid[it] == '#' }

    // for all trees
    return trees.sumOf { tree ->
        // find all trees to the right of it
        trees.filter { it.x == tree.x && it.y > tree.y }.count { tree2 ->
            // see if two other trees are placed to make a square
            val diff = tree2.y - tree.y
            val neededTree1 = tree + IntVec(diff, 0)
            val neededTree2 = tree + IntVec(diff, diff)
            neededTree1.withinBounds(bounds)
                    && neededTree2.withinBounds(bounds)
                    && grid[neededTree1] == '#'
                    && grid[neededTree2] == '#'
        }
    }
}


fun day03_2(lines: List<String>): Any {
    val (grid, bounds) = lines.toCharGrid()
    val trees = bounds.allWithinBounds().filter { grid[it] == '#' }

    return trees.sumOf { tree ->
        trees.filter { it.x >= tree.x && it.y > tree.y }.count { tree2 ->
            val diff = (tree2 - tree).rotateClockwise() // (y, -x)
            val neededTree1 = tree + diff
            val neededTree2 = tree2 + diff
            neededTree1.withinBounds(bounds)
                    && neededTree2.withinBounds(bounds)
                    && grid[neededTree1] == '#'
                    && grid[neededTree2] == '#'
        }
    }
}

fun main() {

//    run("1", fileName = "day03_ex.txt", func = ::day03_1)
    run("2", fileName = "day03_ex.txt", func = ::day03_2)


//    run("1", fileName = "day03.txt", func = ::day03_1)
    run("2", fileName = "day03.txt", func = ::day03_2)
}
