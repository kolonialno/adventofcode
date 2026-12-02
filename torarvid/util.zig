const std = @import("std");

pub fn conv_number(comptime T: type, in: []const u8) anyerror!T {
    return try std.fmt.parseInt(T, in, 10);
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
