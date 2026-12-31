module wasm

// code.v emits the WASM instruction stream for a single function body. It is a
// thin layer over a []u8 buffer with one method per opcode used by the backend,
// analogous to the arm64 backend's asm.v instruction encoders.

pub struct Code {
pub mut:
	bytes []u8
}

@[inline]
pub fn (mut c Code) raw(b u8) {
	c.bytes << b
}

// ---- constants ----

pub fn (mut c Code) i32_const(v i64) {
	c.bytes << 0x41
	// Wrap to a signed 32-bit value so the LEB128 stays in i32 range; e.g.
	// u32(4000000000) must encode as the 32-bit pattern, not a 5-byte i64.
	leb_i(mut c.bytes, i64(i32(v)))
}

pub fn (mut c Code) i64_const(v i64) {
	c.bytes << 0x42
	leb_i(mut c.bytes, v)
}

pub fn (mut c Code) f32_const(v f32) {
	c.bytes << 0x43
	bits := u32(f32_bits(v))
	for i in 0 .. 4 {
		c.bytes << u8((bits >> (8 * i)) & 0xff)
	}
}

pub fn (mut c Code) f64_const(v f64) {
	c.bytes << 0x44
	bits := f64_bits(v)
	for i in 0 .. 8 {
		c.bytes << u8((bits >> (8 * i)) & 0xff)
	}
}

fn f32_bits(v f32) u32 {
	return unsafe { *(&u32(&v)) }
}

fn f64_bits(v f64) u64 {
	return unsafe { *(&u64(&v)) }
}

// ---- locals / globals ----

pub fn (mut c Code) local_get(idx int) {
	c.bytes << 0x20
	leb_u(mut c.bytes, u64(idx))
}

pub fn (mut c Code) local_set(idx int) {
	c.bytes << 0x21
	leb_u(mut c.bytes, u64(idx))
}

pub fn (mut c Code) local_tee(idx int) {
	c.bytes << 0x22
	leb_u(mut c.bytes, u64(idx))
}

pub fn (mut c Code) global_get(idx int) {
	c.bytes << 0x23
	leb_u(mut c.bytes, u64(idx))
}

pub fn (mut c Code) global_set(idx int) {
	c.bytes << 0x24
	leb_u(mut c.bytes, u64(idx))
}

// ---- memory ----

pub fn (mut c Code) load(op u8, align int, offset int) {
	c.bytes << op
	leb_u(mut c.bytes, u64(align))
	leb_u(mut c.bytes, u64(offset))
}

pub fn (mut c Code) store(op u8, align int, offset int) {
	c.bytes << op
	leb_u(mut c.bytes, u64(align))
	leb_u(mut c.bytes, u64(offset))
}

// i32_store / i32_load with natural alignment for a full i32.
pub fn (mut c Code) i32_store(offset int) {
	c.store(0x36, 2, offset)
}

pub fn (mut c Code) i32_store8(offset int) {
	c.store(0x3a, 0, offset)
}

pub fn (mut c Code) i32_load(offset int) {
	c.load(0x28, 2, offset)
}

// ---- control flow ----

pub fn (mut c Code) block_void() {
	c.bytes << 0x02
	c.bytes << 0x40
}

pub fn (mut c Code) loop_void() {
	c.bytes << 0x03
	c.bytes << 0x40
}

pub fn (mut c Code) if_void() {
	c.bytes << 0x04
	c.bytes << 0x40
}

pub fn (mut c Code) else_() {
	c.bytes << 0x05
}

pub fn (mut c Code) end() {
	c.bytes << 0x0b
}

pub fn (mut c Code) br(depth int) {
	c.bytes << 0x0c
	leb_u(mut c.bytes, u64(depth))
}

pub fn (mut c Code) br_if(depth int) {
	c.bytes << 0x0d
	leb_u(mut c.bytes, u64(depth))
}

pub fn (mut c Code) br_table(labels []int, default_label int) {
	c.bytes << 0x0e
	leb_u(mut c.bytes, u64(labels.len))
	for label in labels {
		leb_u(mut c.bytes, u64(label))
	}
	leb_u(mut c.bytes, u64(default_label))
}

pub fn (mut c Code) ret() {
	c.bytes << 0x0f
}

pub fn (mut c Code) call(idx int) {
	c.bytes << 0x10
	leb_u(mut c.bytes, u64(idx))
}

pub fn (mut c Code) drop() {
	c.bytes << 0x1a
}

// ---- SIMD128 (0xfd prefix) ----

const simd_prefix = u8(0xfd)

pub const simd_v128_load = u32(0x00)
pub const simd_v128_store = u32(0x0b)
pub const simd_v128_const = u32(0x0c)
pub const simd_i32x4_splat = u32(0x11)
pub const simd_f32x4_splat = u32(0x13)
pub const simd_i32x4_extract_lane = u32(0x1b)
pub const simd_f32x4_extract_lane = u32(0x1f)
pub const simd_f32x4_replace_lane = u32(0x20)
pub const simd_v128_and = u32(0x4e)
pub const simd_v128_or = u32(0x50)
pub const simd_v128_xor = u32(0x51)
pub const simd_i32x4_add = u32(0xae)
pub const simd_i32x4_sub = u32(0xb1)
pub const simd_i32x4_mul = u32(0xb5)
pub const simd_f32x4_abs = u32(0xe0)
pub const simd_f32x4_neg = u32(0xe1)
pub const simd_f32x4_sqrt = u32(0xe3)
pub const simd_f32x4_add = u32(0xe4)
pub const simd_f32x4_sub = u32(0xe5)
pub const simd_f32x4_mul = u32(0xe6)
pub const simd_f32x4_div = u32(0xe7)
pub const simd_f32x4_min = u32(0xe8)
pub const simd_f32x4_max = u32(0xe9)

fn (mut c Code) simd_op(subop u32) {
	c.bytes << simd_prefix
	leb_u(mut c.bytes, u64(subop))
}

fn (mut c Code) simd_mem_op(subop u32, align int, offset int) {
	c.simd_op(subop)
	leb_u(mut c.bytes, u64(align))
	leb_u(mut c.bytes, u64(offset))
}

pub fn (mut c Code) v128_load(align int, offset int) {
	c.simd_mem_op(simd_v128_load, align, offset)
}

pub fn (mut c Code) v128_store(align int, offset int) {
	c.simd_mem_op(simd_v128_store, align, offset)
}

pub fn (mut c Code) v128_const(bytes [16]u8) {
	c.simd_op(simd_v128_const)
	for b in bytes {
		c.bytes << b
	}
}

pub fn (mut c Code) i32x4_splat() {
	c.simd_op(simd_i32x4_splat)
}

pub fn (mut c Code) f32x4_splat() {
	c.simd_op(simd_f32x4_splat)
}

pub fn (mut c Code) i32x4_extract_lane(lane u8) {
	c.simd_op(simd_i32x4_extract_lane)
	c.bytes << lane
}

pub fn (mut c Code) f32x4_extract_lane(lane u8) {
	c.simd_op(simd_f32x4_extract_lane)
	c.bytes << lane
}

pub fn (mut c Code) f32x4_replace_lane(lane u8) {
	c.simd_op(simd_f32x4_replace_lane)
	c.bytes << lane
}

pub fn (mut c Code) v128_and() {
	c.simd_op(simd_v128_and)
}

pub fn (mut c Code) v128_or() {
	c.simd_op(simd_v128_or)
}

pub fn (mut c Code) v128_xor() {
	c.simd_op(simd_v128_xor)
}

pub fn (mut c Code) i32x4_add() {
	c.simd_op(simd_i32x4_add)
}

pub fn (mut c Code) i32x4_sub() {
	c.simd_op(simd_i32x4_sub)
}

pub fn (mut c Code) i32x4_mul() {
	c.simd_op(simd_i32x4_mul)
}

pub fn (mut c Code) f32x4_abs() {
	c.simd_op(simd_f32x4_abs)
}

pub fn (mut c Code) f32x4_neg() {
	c.simd_op(simd_f32x4_neg)
}

pub fn (mut c Code) f32x4_sqrt() {
	c.simd_op(simd_f32x4_sqrt)
}

pub fn (mut c Code) f32x4_add() {
	c.simd_op(simd_f32x4_add)
}

pub fn (mut c Code) f32x4_sub() {
	c.simd_op(simd_f32x4_sub)
}

pub fn (mut c Code) f32x4_mul() {
	c.simd_op(simd_f32x4_mul)
}

pub fn (mut c Code) f32x4_div() {
	c.simd_op(simd_f32x4_div)
}

pub fn (mut c Code) f32x4_min() {
	c.simd_op(simd_f32x4_min)
}

pub fn (mut c Code) f32x4_max() {
	c.simd_op(simd_f32x4_max)
}
