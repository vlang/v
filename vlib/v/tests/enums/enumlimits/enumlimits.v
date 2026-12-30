module enumlimits

const base = 10

pub const size = 4
pub const derived = base + size
pub const bit = u8(3)
pub const high_bit = u64(1) << 63
pub const all_bits = u64(0xffffffffffffffff)
pub const half = all_bits >> 1
pub const low_byte = ~u8(0)
pub const all_u16 = ~u16(0)
pub const all_u32 = ~u32(0)
pub const typed = u32(5) ^ int(-1)
pub const from_member = int(Source.second)

pub enum Source {
	first = 7
	second
}

pub enum Derived {
	a = derived
}
