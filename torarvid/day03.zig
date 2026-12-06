const std = @import("std");
const util = @import("util.zig");

const Map = struct {
    width: usize,
    height: usize,
    map: [][]const u8,

    const Self = @This();

    fn is_tree(self: Self, x: isize, y: isize) bool {
        if (x < 0 or x >= self.width or y < 0 or y >= self.height) {
            return false;
        }
        return self.map[@intCast(y)][@intCast(x)] == '#';
    }

    fn count_at(self: Self, x: usize, y: usize) u32 {
        if (!self.is_tree(@intCast(x), @intCast(y))) {
            return 0;
        }
        const bound_y = self.height - y;
        const bound_x = self.width - x;
        const bound = if (bound_x < bound_y) bound_x else bound_y;
        var count: u32 = 0;
        for (1..bound) |offset| {
            if (self.is_tree(@intCast(x), @intCast(y + offset)) and
                self.map[y][x + offset] == '#' and
                self.map[y + offset][x + offset] == '#')
            {
                count += 1;
            }
        }
        return count;
    }

    fn count_at_w_rotation(self: Self, xu: usize, yu: usize) u32 {
        const x: isize = @intCast(xu);
        const y: isize = @intCast(yu);
        if (!self.is_tree(x, y)) {
            return 0;
        }
        const bound = if (self.width < self.height) self.width else self.height;
        var count: u32 = 0;
        for (1..bound) |offsetu| {
            const offset: isize = @intCast(offsetu);
            for (0..offsetu) |down_stepsu| {
                const down_steps: isize = @intCast(down_stepsu);
                if (self.is_tree(x - down_steps, y + offset - down_steps) and
                    self.is_tree(x + offset - down_steps, y + down_steps) and
                    self.is_tree(x + offset - 2 * down_steps, y + offset))
                {
                    count += 1;
                }
            }
        }
        return count;
    }
};

fn task(reader: *std.Io.Reader, allocator: std.mem.Allocator) !struct { isize, isize } {
    const lines = try util.read_as([]const u8, reader, allocator, util.conv_noop);
    defer allocator.free(lines);
    const map: Map = .{ .width = lines[0].len, .height = lines.len, .map = lines };
    var part1: u32 = 0;
    var part2: u32 = 0;
    for (0..map.height) |y| {
        for (0..map.width) |x| {
            part1 += map.count_at(x, y);
            part2 += map.count_at_w_rotation(x, y);
        }
    }

    return .{ part1, part2 };
}

pub fn main(init: std.process.Init) !void {
    try util.run(init.io, init.gpa, 3, task);
}

test "t1" {
    const input =
        \\#...#
        \\.....
        \\.....
        \\.....
        \\#...#
    ;
    try util.test_line(input, .{ 1, 1 }, task);
}
test "t2" {
    const input =
        \\#.###
        \\.##.#
        \\##.##
        \\.#.#.
        \\.##.#
    ;
    try util.test_line(input, .{ 1, 5 }, task);
}
test "t3" {
    const input =
        \\#..#
        \\.##.
        \\.##.
        \\#..#
    ;
    try util.test_line(input, .{ 2, 2 }, task);
}
test "t4" {
    const input =
        \\#.#.#
        \\.....
        \\#.#.#
        \\.....
        \\#.#.#
    ;
    try util.test_line(input, .{ 5, 6 }, task);
}
test "t5" {
    const input =
        \\#####
        \\#####
        \\#####
        \\#####
        \\#####
    ;
    try util.test_line(input, .{ 30, 50 }, task);
}
test "t6" {
    const input =
        \\.#...
        \\....#
        \\.....
        \\#....
        \\...#.
    ;
    try util.test_line(input, .{ 0, 1 }, task);
}
test "t7" {
    const input =
        \\..#..
        \\.....
        \\#...#
        \\.....
        \\..#..
    ;
    try util.test_line(input, .{ 0, 1 }, task);
}
test "t8" {
    const input =
        \\..#....
        \\....#..
        \\.#....#
        \\...#...
        \\#....#.
        \\..#....
        \\....#..
    ;
    try util.test_line(input, .{ 0, 6 }, task);
}
test "t9" {
    const input =
        \\#######
        \\#######
        \\#######
        \\#######
        \\#######
        \\#######
        \\#######
    ;
    try util.test_line(input, .{ 91, 196 }, task);
}
