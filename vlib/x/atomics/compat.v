module atomics

// Explicit per-type entry points built on the generic API. All use .seq_cst,
// matching the legacy un-suffixed functions. The generic functions in ordering.v
// provide the non-default orderings.
// All operations below are non-blocking and lock-free (CAS retry loops where
// needed); ptr must be properly aligned and point to a stable value.

// load_i8 atomically loads a i8 with sequential consistency; non-blocking and lock-free.
pub fn load_i8(ptr &i8) i8 { return load(ptr, .seq_cst) }

// store_i8 atomically stores a i8 with sequential consistency; non-blocking and lock-free.
pub fn store_i8(ptr &i8, val i8) { store(ptr, val, .seq_cst) }

// add_i8 atomically adds to a i8 with sequential consistency; non-blocking and lock-free.
pub fn add_i8(ptr &i8, val i8) i8 { return add(ptr, val, .seq_cst) }

// swap_i8 atomically swaps a i8 with sequential consistency; non-blocking and lock-free.
pub fn swap_i8(ptr &i8, val i8) i8 { return swap(ptr, val, .seq_cst) }

// cas_i8 compares and swaps a i8 with sequential consistency; non-blocking and lock-free.
pub fn cas_i8(ptr &i8, old i8, new i8) bool { return cas(ptr, old, new, .seq_cst) }

// and_i8 atomically ANDs a i8 with sequential consistency; non-blocking and lock-free.
pub fn and_i8(ptr &i8, mask i8) i8 { return and(ptr, mask, .seq_cst) }

// or_i8 atomically ORs a i8 with sequential consistency; non-blocking and lock-free.
pub fn or_i8(ptr &i8, mask i8) i8 { return or_(ptr, mask, .seq_cst) }

// load_i16 atomically loads a i16 with sequential consistency; non-blocking and lock-free.
pub fn load_i16(ptr &i16) i16 { return load(ptr, .seq_cst) }

// store_i16 atomically stores a i16 with sequential consistency; non-blocking and lock-free.
pub fn store_i16(ptr &i16, val i16) { store(ptr, val, .seq_cst) }

// add_i16 atomically adds to a i16 with sequential consistency; non-blocking and lock-free.
pub fn add_i16(ptr &i16, val i16) i16 { return add(ptr, val, .seq_cst) }

// swap_i16 atomically swaps a i16 with sequential consistency; non-blocking and lock-free.
pub fn swap_i16(ptr &i16, val i16) i16 { return swap(ptr, val, .seq_cst) }

// cas_i16 compares and swaps a i16 with sequential consistency; non-blocking and lock-free.
pub fn cas_i16(ptr &i16, old i16, new i16) bool { return cas(ptr, old, new, .seq_cst) }

// and_i16 atomically ANDs a i16 with sequential consistency; non-blocking and lock-free.
pub fn and_i16(ptr &i16, mask i16) i16 { return and(ptr, mask, .seq_cst) }

// or_i16 atomically ORs a i16 with sequential consistency; non-blocking and lock-free.
pub fn or_i16(ptr &i16, mask i16) i16 { return or_(ptr, mask, .seq_cst) }

// load_u8 atomically loads a u8 with sequential consistency; non-blocking and lock-free.
pub fn load_u8(ptr &u8) u8 { return load(ptr, .seq_cst) }

// store_u8 atomically stores a u8 with sequential consistency; non-blocking and lock-free.
pub fn store_u8(ptr &u8, val u8) { store(ptr, val, .seq_cst) }

// add_u8 atomically adds to a u8 with sequential consistency; non-blocking and lock-free.
pub fn add_u8(ptr &u8, val u8) u8 { return add(ptr, val, .seq_cst) }

// swap_u8 atomically swaps a u8 with sequential consistency; non-blocking and lock-free.
pub fn swap_u8(ptr &u8, val u8) u8 { return swap(ptr, val, .seq_cst) }

// cas_u8 compares and swaps a u8 with sequential consistency; non-blocking and lock-free.
pub fn cas_u8(ptr &u8, old u8, new u8) bool { return cas(ptr, old, new, .seq_cst) }

// and_u8 atomically ANDs a u8 with sequential consistency; non-blocking and lock-free.
pub fn and_u8(ptr &u8, mask u8) u8 { return and(ptr, mask, .seq_cst) }

// or_u8 atomically ORs a u8 with sequential consistency; non-blocking and lock-free.
pub fn or_u8(ptr &u8, mask u8) u8 { return or_(ptr, mask, .seq_cst) }

// load_u16 atomically loads a u16 with sequential consistency; non-blocking and lock-free.
pub fn load_u16(ptr &u16) u16 { return load(ptr, .seq_cst) }

// store_u16 atomically stores a u16 with sequential consistency; non-blocking and lock-free.
pub fn store_u16(ptr &u16, val u16) { store(ptr, val, .seq_cst) }

// add_u16 atomically adds to a u16 with sequential consistency; non-blocking and lock-free.
pub fn add_u16(ptr &u16, val u16) u16 { return add(ptr, val, .seq_cst) }

// swap_u16 atomically swaps a u16 with sequential consistency; non-blocking and lock-free.
pub fn swap_u16(ptr &u16, val u16) u16 { return swap(ptr, val, .seq_cst) }

// cas_u16 compares and swaps a u16 with sequential consistency; non-blocking and lock-free.
pub fn cas_u16(ptr &u16, old u16, new u16) bool { return cas(ptr, old, new, .seq_cst) }

// and_u16 atomically ANDs a u16 with sequential consistency; non-blocking and lock-free.
pub fn and_u16(ptr &u16, mask u16) u16 { return and(ptr, mask, .seq_cst) }

// or_u16 atomically ORs a u16 with sequential consistency; non-blocking and lock-free.
pub fn or_u16(ptr &u16, mask u16) u16 { return or_(ptr, mask, .seq_cst) }

$if !amd64 && !i386 {

	// load_i32 atomically loads a i32 with sequential consistency; non-blocking and lock-free.
	pub fn load_i32(ptr &i32) i32 { return load(ptr, .seq_cst) }

	// store_i32 atomically stores a i32 with sequential consistency; non-blocking and lock-free.
	pub fn store_i32(ptr &i32, val i32) { store(ptr, val, .seq_cst) }

	// add_i32 atomically adds to a i32 with sequential consistency; non-blocking and lock-free.
	pub fn add_i32(ptr &i32, val i32) i32 { return add(ptr, val, .seq_cst) }

	// swap_i32 atomically swaps a i32 with sequential consistency; non-blocking and lock-free.
	pub fn swap_i32(ptr &i32, val i32) i32 { return swap(ptr, val, .seq_cst) }

	// cas_i32 compares and swaps a i32 with sequential consistency; non-blocking and lock-free.
	pub fn cas_i32(ptr &i32, old i32, new i32) bool { return cas(ptr, old, new, .seq_cst) }

	// and_i32 atomically ANDs a i32 with sequential consistency; non-blocking and lock-free.
	pub fn and_i32(ptr &i32, mask i32) i32 { return and(ptr, mask, .seq_cst) }

	// or_i32 atomically ORs a i32 with sequential consistency; non-blocking and lock-free.
	pub fn or_i32(ptr &i32, mask i32) i32 { return or_(ptr, mask, .seq_cst) }

	// load_i64 atomically loads a i64 with sequential consistency; non-blocking and lock-free.
	pub fn load_i64(ptr &i64) i64 { return load(ptr, .seq_cst) }

	// store_i64 atomically stores a i64 with sequential consistency; non-blocking and lock-free.
	pub fn store_i64(ptr &i64, val i64) { store(ptr, val, .seq_cst) }

	// add_i64 atomically adds to a i64 with sequential consistency; non-blocking and lock-free.
	pub fn add_i64(ptr &i64, val i64) i64 { return add(ptr, val, .seq_cst) }

	// swap_i64 atomically swaps a i64 with sequential consistency; non-blocking and lock-free.
	pub fn swap_i64(ptr &i64, val i64) i64 { return swap(ptr, val, .seq_cst) }

	// cas_i64 compares and swaps a i64 with sequential consistency; non-blocking and lock-free.
	pub fn cas_i64(ptr &i64, old i64, new i64) bool { return cas(ptr, old, new, .seq_cst) }

	// and_i64 atomically ANDs a i64 with sequential consistency; non-blocking and lock-free.
	pub fn and_i64(ptr &i64, mask i64) i64 { return and(ptr, mask, .seq_cst) }

	// or_i64 atomically ORs a i64 with sequential consistency; non-blocking and lock-free.
	pub fn or_i64(ptr &i64, mask i64) i64 { return or_(ptr, mask, .seq_cst) }

	// load_u32 atomically loads a u32 with sequential consistency; non-blocking and lock-free.
	pub fn load_u32(ptr &u32) u32 { return load(ptr, .seq_cst) }

	// store_u32 atomically stores a u32 with sequential consistency; non-blocking and lock-free.
	pub fn store_u32(ptr &u32, val u32) { store(ptr, val, .seq_cst) }

	// add_u32 atomically adds to a u32 with sequential consistency; non-blocking and lock-free.
	pub fn add_u32(ptr &u32, val u32) u32 { return add(ptr, val, .seq_cst) }

	// swap_u32 atomically swaps a u32 with sequential consistency; non-blocking and lock-free.
	pub fn swap_u32(ptr &u32, val u32) u32 { return swap(ptr, val, .seq_cst) }

	// cas_u32 compares and swaps a u32 with sequential consistency; non-blocking and lock-free.
	pub fn cas_u32(ptr &u32, old u32, new u32) bool { return cas(ptr, old, new, .seq_cst) }

	// and_u32 atomically ANDs a u32 with sequential consistency; non-blocking and lock-free.
	pub fn and_u32(ptr &u32, mask u32) u32 { return and(ptr, mask, .seq_cst) }

	// or_u32 atomically ORs a u32 with sequential consistency; non-blocking and lock-free.
	pub fn or_u32(ptr &u32, mask u32) u32 { return or_(ptr, mask, .seq_cst) }

	// load_u64 atomically loads a u64 with sequential consistency; non-blocking and lock-free.
	pub fn load_u64(ptr &u64) u64 { return load(ptr, .seq_cst) }

	// store_u64 atomically stores a u64 with sequential consistency; non-blocking and lock-free.
	pub fn store_u64(ptr &u64, val u64) { store(ptr, val, .seq_cst) }

	// add_u64 atomically adds to a u64 with sequential consistency; non-blocking and lock-free.
	pub fn add_u64(ptr &u64, val u64) u64 { return add(ptr, val, .seq_cst) }

	// swap_u64 atomically swaps a u64 with sequential consistency; non-blocking and lock-free.
	pub fn swap_u64(ptr &u64, val u64) u64 { return swap(ptr, val, .seq_cst) }

	// cas_u64 compares and swaps a u64 with sequential consistency; non-blocking and lock-free.
	pub fn cas_u64(ptr &u64, old u64, new u64) bool { return cas(ptr, old, new, .seq_cst) }

	// and_u64 atomically ANDs a u64 with sequential consistency; non-blocking and lock-free.
	pub fn and_u64(ptr &u64, mask u64) u64 { return and(ptr, mask, .seq_cst) }

	// or_u64 atomically ORs a u64 with sequential consistency; non-blocking and lock-free.
	pub fn or_u64(ptr &u64, mask u64) u64 { return or_(ptr, mask, .seq_cst) }
}
