// vtest vflags: -autofree -gc none -d track_heap
module big

#include "@VEXEROOT/vlib/math/big/testdata/arithmetic_heap_tracking.h"

fn C.big_heap_start()
fn C.big_heap_stop()
fn C.big_heap_live_count() int
fn C.big_heap_live_bytes() u64

fn division_and_square_root() bool {
	a := integer_from_int(1000000)
	b := integer_from_int(7)
	q := a / b
	r := a.isqrt()
	return q.int() == 142857 && r.int() == 1000 && a.int() == 1000000
}

fn square_root_of_small_values() bool {
	for n in [0, 1, 2, 15, 16, 17] {
		a := integer_from_int(n)
		b := a.isqrt()
		c := a.isqrt_checked() or { return false }
		if b.int() != c.int() || b.int() * b.int() > n
			|| (b.int() + 1) * (b.int() + 1) <= n || a.int() != n {
			return false
		}
	}
	return true
}

fn test_division_and_square_root_release_owned_digits() {
	C.big_heap_start()
	valid := division_and_square_root()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'division and square root retained ${remaining} allocations (${bytes} bytes)'
}

fn test_square_root_small_values_release_owned_digits() {
	C.big_heap_start()
	valid := square_root_of_small_values()
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert valid
	assert remaining == 0, 'small square roots retained ${remaining} allocations (${bytes} bytes)'
}
