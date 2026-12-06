const std = @import("std");

pub fn conv_number(comptime T: type, in: []const u8) anyerror!T {
    return try std.fmt.parseInt(T, in, 10);
}

pub fn conv_noop(comptime T: type, in: []const u8) anyerror!T {
    return in;
}

pub fn read_as(
    comptime T: type,
    reader: *std.Io.Reader,
    allocator: std.mem.Allocator,
    comptime conv_fn: fn (comptime T: type, in: []const u8) anyerror!T,
) ![]T {
    var list: std.ArrayList(T) = .empty;
    errdefer list.deinit(allocator);

    while (try reader.takeDelimiter('\n')) |line| {
        const elem = try conv_fn(T, line);
        try list.append(allocator, elem);
    }

    return list.toOwnedSlice(allocator);
}

pub fn run(io: std.Io, allocator: std.mem.Allocator, day: u4, task: anytype) !void {
    var pathbuf: [20]u8 = undefined;
    const path = try std.mem.print(&pathbuf, "inputs/day{d:0>2}.txt", .{day});
    const file = try std.Io.Dir.cwd().openFile(io, path, .{});
    defer file.close(io);

    var buffer: [1024 * 1024]u8 = undefined;
    var reader = file.reader(io, &buffer);

    const result = try task(&reader.interface, allocator);
    std.debug.print("Part 1: {any}\nPart 2: {any}\n", result);
}

pub fn test_line(line: []const u8, expected: anytype, task: anytype) !void {
    var reader = std.Io.Reader.fixed(line);
    const result = try task(&reader, std.testing.allocator);
    try std.testing.expectEqual(expected, result);
}

pub fn test_input(input: [][]const u8, expected: anytype, task: anytype) !void {
    var reader = std.Io.Reader.fixed(input);
    const result = try task(&reader, std.testing.allocator);
    try std.testing.expectEqual(expected, result);
}
