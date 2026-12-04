const std = @import("std");
const util = @import("util.zig");

fn task(reader: *std.Io.Reader, allocator: std.mem.Allocator) !struct { usize, usize } {
    const pattern = "roygbv";
    var index: usize = 0;
    var part1: usize = 0;
    const lines = try util.read_as([]const u8, reader, allocator, util.conv_noop);
    defer allocator.free(lines);
    const program = lines[0];
    var counts: [6]usize = @splat(0);
    for (0..program.len) |i| {
        const b = program[i];
        const new_index = std.mem.findScalar(u8, pattern, b) orelse unreachable;
        part1 = part1 + new_index - index;
        if (new_index <= index) {
            part1 += 6;
        }
        const count_index = (6 - new_index) % 6;
        counts[count_index] += 1;

        index = new_index;
    }

    var part2: usize = 0;
    var jump_offset: usize = 6;
    for (0..6) |i| {
        if (counts[i] > 0) {
            part2 += jump_offset + 6 * (counts[i] - 1);
            jump_offset = 5;
        } else {
            jump_offset -= 1;
        }
    }

    return .{ part1, part2 };
}

pub fn main(init: std.process.Init) !void {
    try util.run(init.io, init.gpa, 2, task);
}

fn test_fn(prog: []const u8, expected: anytype) !void {
    var reader = std.Io.Reader.fixed(prog);
    const result = try task(&reader, std.testing.allocator);
    try std.testing.expectEqual(expected, result);
}

test "day02" {
    try test_fn("obbvb", .{ 16, 25 });
    try test_fn("roygbv", .{ 11, 31 });
    try test_fn("vbgyor", .{ 30, 31 });
    try test_fn("vvvvvv", .{ 35, 35 });
    try test_fn("rybryb", .{ 16, 32 });
    try test_fn("vrvbvg", .{ 21, 33 });
    try test_fn("groovyyoyo", .{ 37, 55 });
    try test_fn("roygbvroygbvroygbv", .{ 23, 103 });
}
