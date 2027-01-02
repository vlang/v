module main

@[noalloc]
fn C.atomic_load_ptr(voidptr) voidptr

@[noalloc]
fn C.atomic_store_ptr(voidptr, voidptr)

fn C.atomic_compare_exchange_strong_ptr(voidptr, voidptr, C.ptrdiff_t) bool
fn C.atomic_exchange_ptr(voidptr, voidptr) voidptr
fn C.atomic_load_byte(voidptr) u8
fn C.atomic_store_byte(voidptr, u8)
fn C.atomic_fetch_add_byte(voidptr, u8) u8
fn C.atomic_compare_exchange_weak_byte(voidptr, voidptr, u8) bool
fn C.atomic_load_u16(voidptr) u16
fn C.atomic_exchange_u16(voidptr, u16) u16
fn C.atomic_fetch_sub_u16(voidptr, u16) u16
fn C.atomic_load_u32(voidptr) u32
fn C.atomic_store_u32(voidptr, u32)
fn C.atomic_fetch_add_u32(voidptr, u32) u32
fn C.atomic_fetch_sub_u32(voidptr, u32) u32
fn C.atomic_compare_exchange_strong_u32(voidptr, voidptr, u32) bool
fn C.atomic_load_u64(voidptr) u64
fn C.atomic_store_u64(voidptr, u64)
fn C.atomic_fetch_add_u64(voidptr, u64) u64
fn C.atomic_exchange_u64(voidptr, u64) u64
fn C.atomic_compare_exchange_weak_u64(voidptr, voidptr, u64) bool
fn C.atomic_thread_fence(i32)
fn C.cpu_relax()
fn C.__builtin_clz(x u32) i32
fn C.__builtin_clzll(x u64) i32
fn C.__builtin_ctz(x u32) i32
fn C.__builtin_ctzll(x u64) i32
fn C.__builtin_popcount(x u32) i32
fn C.__builtin_popcountll(x u64) i32

struct Other {
	x int
}

fn bits(x u64) {
	println(C.__builtin_clzll(x))
	println(C.__builtin_ctzll(x))
	println(C.__builtin_popcountll(x))
	println(C.__builtin_clz(u32(x)))
	println(C.__builtin_ctz(u32(x)))
	println(C.__builtin_popcount(u32(x)))
}

struct Node {
	x int
}

fn cas(p voidptr, old voidptr, v u32) bool {
	return C.atomic_compare_exchange_strong_u32(p, old, v)
}

fn main() {
	bits(1)
	bits(0xff00)
	bits(0x8000_0000_8000_0000)
	bits(0x1234_5678_9abc_def0)
	p := unsafe { malloc(16) }
	q := unsafe { malloc(16) }
	pv := unsafe { voidptr(p) }
	qv := unsafe { voidptr(q) }
	C.atomic_store_u64(pv, u64(0x1122334455667788))
	C.atomic_store_u64(qv, u64(0))
	println(C.atomic_load_byte(pv))
	println(C.atomic_load_u16(pv))
	println(C.atomic_load_u32(pv))
	println(C.atomic_load_u64(pv))
	println(C.atomic_fetch_add_byte(pv, 250))
	println(C.atomic_load_u64(pv))
	println(C.atomic_fetch_sub_u16(pv, 65535))
	println(C.atomic_load_u64(pv))
	println(C.atomic_exchange_u16(pv, 1234))
	println(C.atomic_fetch_add_u32(pv, 4294967295))
	println(C.atomic_fetch_sub_u32(pv, 13))
	println(C.atomic_load_u64(pv))
	println(cas(pv, qv, 77))
	println(C.atomic_load_u64(qv))
	println(cas(pv, qv, 77))
	println(C.atomic_load_u64(pv))
	println(C.atomic_compare_exchange_weak_byte(pv, qv, 9))
	println(C.atomic_compare_exchange_weak_byte(pv, qv, 9))
	println(C.atomic_load_u64(pv))
	println(C.atomic_fetch_add_u64(pv, u64(3)))
	println(C.atomic_exchange_u64(pv, u64(5)))
	println(C.atomic_compare_exchange_weak_u64(pv, qv, u64(6)))
	println(C.atomic_compare_exchange_weak_u64(pv, qv, u64(6)))
	C.atomic_thread_fence(5)
	C.cpu_relax()
	println(C.atomic_load_u64(pv))
	println(C.atomic_exchange_ptr(pv, qv) == qv)
	println(C.atomic_load_ptr(pv) == qv)
	C.atomic_store_ptr(pv, pv)
	println(C.atomic_load_ptr(pv) == pv)
}
