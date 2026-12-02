const std = @import("std");
const util = @import("util.zig");

fn hash_map_value_sorter(comptime K: type, comptime V: type) type {
    return struct {
        map: std.AutoHashMapUnmanaged(K, V),
        allocator: std.mem.Allocator,

        const Self = @This();

        fn init(map: std.AutoHashMapUnmanaged(K, V), allocator: std.mem.Allocator) Self {
            return .{ .map = map, .allocator = allocator };
        }

        pub fn gt(self: Self, x: K, y: K) bool {
            const xv = self.map.get(x) orelse unreachable;
            const yv = self.map.get(y) orelse unreachable;
            return xv > yv;
        }

        fn sorted_keys(self: Self) ![]K {
            var keys: std.ArrayList(K) = .empty;
            errdefer keys.deinit(self.allocator);
            var iter = self.map.keyIterator();
            while (iter.next()) |key| {
                try keys.append(self.allocator, key.*);
            }
            const slice = try keys.toOwnedSlice(self.allocator);
            std.mem.sort(K, slice, self, Self.gt);
            return slice;
        }
    };
}

pub fn day01(reader: *std.Io.Reader, allocator: std.mem.Allocator) !struct { u32, u32 } {
    const numbers = try util.read_as(u32, reader, allocator, util.conv_number);
    defer allocator.free(numbers);

    var map: std.AutoHashMapUnmanaged(u32, u32) = .empty;
    defer map.deinit(allocator);

    for (numbers) |n| {
        const entry = try map.getOrPut(allocator, n);
        if (!entry.found_existing) {
            entry.value_ptr.* = 0;
        }
        entry.value_ptr.* += 1;
    }

    const Sorter = hash_map_value_sorter(u32, u32);
    const sorted = try Sorter.init(map, allocator).sorted_keys();
    defer allocator.free(sorted);

    const sum = sorted[0] * sorted[1] * sorted[2];
    const sum2 = sorted[sorted.len - 1] * sorted[sorted.len - 2] * sorted[sorted.len - 3];
    return .{ sum, sum2 };
}

fn run(io: std.Io, allocator: std.mem.Allocator) !void {
    const file = try std.Io.Dir.cwd().openFile(io, "inputs/day01.txt", .{});
    defer file.close(io);

    var buffer: [1024 * 1024]u8 = undefined;
    var reader = file.reader(io, &buffer);

    const result = try day01(&reader.interface, allocator);
    std.debug.print("Part 1: {d}\nPart 2: {d}\n", result);
}

pub fn main(init: std.process.Init) !void {
    try run(init.io, init.gpa);
}

test "day01" {
    const raw =
        \\57
        \\57
        \\55
        \\57
        \\76
        \\78
        \\57
        \\45
        \\43
        \\78
        \\43
        \\76
        \\43
        \\78
        \\57
        \\45
        \\57
        \\76
        \\43
        \\43
        \\76
    ;
    var reader = std.Io.Reader.fixed(raw);
    const result = try day01(&reader, std.testing.allocator);
    try std.testing.expectEqual(.{ 186276, 193050 }, result);
}

test "day01_2" {
    try run(std.testing.io, std.testing.allocator);
}
