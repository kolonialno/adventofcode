const std = @import("std");
const util = @import("util.zig");

fn try_with_len(len: usize, line: []const u8) bool {
    for (0..len) |offset| {
        var known_color: ?u8 = null;
        for (0..line.len) |i| {
            const idx = i * len + offset;
            if (idx >= line.len) {
                break;
            }
            const c = line[idx];
            if (c == '?' or c == known_color) {
                continue;
            }
            if (known_color == null) {
                known_color = c;
                continue;
            }
            return false;
        }
    }
    return true;
}

fn length(line: []const u8) usize {
    for (1..line.len + 1) |len| {
        if (try_with_len(len, line)) {
            return len;
        }
    }
    return 0;
}

fn task(reader: *std.Io.Reader, allocator: std.mem.Allocator) !struct { usize, usize } {
    const lines = try util.read_as([]const u8, reader, allocator, util.conv_noop);
    defer allocator.free(lines);
    var part1: usize = 0;
    var total_len: usize = 0;
    for (lines) |line| {
        total_len += line.len;
        part1 += length(line);
    }
    const buf = try allocator.alloc(u8, total_len);
    defer allocator.free(buf);
    var offset: usize = 0;
    for (lines) |line| {
        std.mem.copyForwards(u8, buf[offset..], line);
        offset += line.len;
    }
    const part2 = length(buf);
    return .{ part1, part2 };
}

pub fn main(init: std.process.Init) !void {
    try util.run(init.io, init.gpa, 4, task);
}

test "t1" {
    const input =
        \\rgbrgbrgbr
        \\?rv
        \\o??v???y
        \\??bg?v??
        \\??b?????
        \\???
    ;
    try util.test_line(input, .{ 16, 29 }, task);
}

test "t2" {
    const input =
        \\rro??
        \\?g
        \\?g???
        \\??r?????
        \\??g?
        \\??
        \\yy?v?o
        \\???v
        \\b?g??
        \\?y??v?or
        \\????r?o
        \\??
        \\?????
        \\?r??v?r
    ;
    try util.test_line(input, .{ 31, 16 }, task);
}
