const std = @import("std");
const util = @import("util.zig");

fn p1(nums: []std.ArrayList(u64), ops: []const u8) u64 {
    var result: u64 = 0;
    var split = std.mem.splitScalar(u8, ops, ' ');
    var offset: usize = 0;
    while (split.next()) |op| {
        if (std.mem.eql(u8, op, "")) {
            continue;
        }
        var sub_result = nums[0].items[offset];
        if (std.mem.eql(u8, op, "*")) {
            for (1..nums.len) |row| {
                sub_result *= nums[row].items[offset];
            }
        } else if (std.mem.eql(u8, op, "+")) {
            for (1..nums.len) |row| {
                sub_result += nums[row].items[offset];
            }
        } else unreachable;
        offset += 1;
        result += sub_result;
    }
    return result;
}

pub fn run(input: []const []u8, allocator: std.mem.Allocator) !void {
    defer {
        for (input) |line| {
            allocator.free(line);
        }
        allocator.free(input);
    }
    var lines_buf: [1024]std.ArrayList(u64) = undefined;
    var lines = std.ArrayList(std.ArrayList(u64)).initBuffer(&lines_buf);
    var buf: [8192]u64 = undefined;
    var buf_offset: usize = 0;
    const num_lines = input.len;
    for (0..num_lines - 1) |i| {
        var nums = std.ArrayList(u64).initBuffer(buf[buf_offset..]);
        var split = std.mem.splitScalar(u8, input[i], ' ');
        var count: usize = 0;
        while (split.next()) |raw| {
            if (std.mem.eql(u8, raw, "")) continue;
            const num = std.fmt.parseInt(u64, raw, 10) catch unreachable;
            nums.appendBounded(num) catch unreachable;
            count += 1;
        }
        buf_offset += count;
        try lines.appendBounded(nums);
    }

    const part1 = p1(lines.items, input[num_lines - 1]);
    std.debug.print("Part 1: {d}\n", .{part1});

    // const part2 = p2(&ranges);
    // std.debug.print("Part 2: {d}\n", .{part2});
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.page_allocator;
    const input = try util.file_as_strings(init.io, "inputs/day06.txt", allocator);
    try run(input, allocator);
}

test "day" {
    const raw =
        \\123 328  51 64
        \\ 45 64  387 23
        \\  6 98  215 314
        \\*   +   *   +
    ;
    var reader = std.Io.Reader.fixed(raw);

    const allocator = std.testing.allocator;
    const input = try util.read_as_strings(&reader, allocator);
    try run(input, allocator);
}
