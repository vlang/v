module shift_const_values

// These name the builtin `max_u32`, whatever a script that imports this module calls its own
// top-level variables. The u32 sum wraps to 0 and `~max_u32` is 0: both constants are 3.
pub const wrapped_sum = (max_u32 + 1) / 2 + 3
pub const inverted = ~max_u32 / 2 + 3

// 8, too large a count for a `u8`.
pub const eight = max_u32 - 4294967287
