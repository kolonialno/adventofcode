const std = @import("std");
const util = @import("util.zig");

const Op = union(enum) {
    val: u8,
    mul: u8,
    div: u8,
    replace: struct { u8, u8 },
    oct: void,
    bksp: void,

    fn apply(self: Op, value: u32) !u32 {
        var buf: [100]u8 = undefined;
        const new = blk: switch (self) {
            Op.val => |v| value * 10 + v,
            Op.mul => |v| value * v,
            Op.div => |v| value / v,
            Op.replace => |repl| {
                const from, const to = repl;
                const str = try std.fmt.bufPrint(&buf, "{d}", .{value});
                std.mem.replaceScalar(u8, str, '0' + from, '0' + to);
                break :blk try std.fmt.parseInt(u32, str, 10);
            },
            Op.oct => {
                const oct = try std.fmt.bufPrint(&buf, "{o}", .{value});
                break :blk try std.fmt.parseInt(u32, oct, 10);
            },
            Op.bksp => value / 10,
        };
        return if (new > 9999) value else new;
    }

    fn parse(s: []const u8) Op {
        if (s[1] == '*') {
            return .{ .mul = (s[2] - '0') };
        }
        if (s[1] == '/') {
            return .{ .div = (s[2] - '0') };
        }
        if (s[2] == '-') {
            return .{ .replace = .{ s[1] - '0', s[4] - '0' } };
        }
        if (s[1] == 'o') {
            return .{ .oct = {} };
        }
        if (s[1] == 'b') {
            return .{ .bksp = {} };
        }
        return .{ .val = s[1] - '0' };
    }
};

fn run(
    ops: []const Op,
    map: *std.AutoArrayHashMapUnmanaged(u32, void),
    rounds: ?usize,
    allocator: std.mem.Allocator,
) !void {
    const limit = rounds orelse 10000;
    for (0..limit) |_| {
        const old_len = map.count();
        const keys = try allocator.dupe(u32, map.keys());
        defer allocator.free(keys);
        for (keys) |num| {
            for (ops) |op| {
                const new = try op.apply(num);
                try map.put(allocator, new, {});
            }
        }
        if (map.count() == old_len) {
            break;
        }
    }
}

fn task(reader: *std.Io.Reader, allocator: std.mem.Allocator) !struct { usize, usize } {
    const line = try reader.takeDelimiter('\n') orelse unreachable;

    var list: std.ArrayList(Op) = .empty;
    defer list.deinit(allocator);
    var iter = std.mem.splitScalar(u8, line, ' ');
    while (iter.next()) |part| {
        try list.append(allocator, Op.parse(part));
    }

    var map: std.AutoArrayHashMapUnmanaged(u32, void) = .empty;
    defer map.deinit(allocator);
    try map.put(allocator, 0, {});

    try run(list.items, &map, 3, allocator);
    var part1: u32 = 0;
    for (map.keys()) |num| {
        part1 += num;
    }

    try run(list.items, &map, null, allocator);
    var part2: u32 = 0;
    for (map.keys()) |num| {
        part2 += num;
    }

    return .{ part1, part2 };
}

pub fn main(init: std.process.Init) !void {
    try util.run(init.io, init.gpa, 5, task);
}

test "t1" {
    const input = "[9] [*9] [/2] [1->9] [oct] [bksp]";
    try util.test_line(input, .{ 4268, 35332647 }, task);
}
