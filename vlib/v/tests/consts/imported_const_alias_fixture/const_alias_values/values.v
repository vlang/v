module const_alias_values

pub const base = u32(0x12345678)
pub const alias = base
pub const chained = alias
pub const expr = base + u32(7)
