// vtest vflags: -autofree -gc none -d track_heap
module big

#include "@VEXEROOT/vlib/math/big/testdata/arithmetic_heap_tracking.h"

fn C.big_heap_start()
fn C.big_heap_stop()
fn C.big_heap_live_count() int
fn C.big_heap_live_bytes() u64

// toom3_live_allocation_limit is the number of allocations a single top-level
// toom3 call currently keeps alive under -autofree (the function is @[manualfree]).
// Copying the a0/a1/a2 operand slices instead of viewing them adds 3 more.
const toom3_live_allocation_limit = 52

fn test_toom3_operand_slices_are_not_copied() {
	operand_a := []u64{len: toom3_multiplication_limit, init: u64(index + 1)}
	operand_b := []u64{len: toom3_multiplication_limit, init: u64(2 * index + 3)}
	mut storage := []u64{len: 2 * toom3_multiplication_limit}
	mut expected := []u64{len: 2 * toom3_multiplication_limit}
	karatsuba_multiply_digit_array(operand_a, operand_b, mut expected)
	C.big_heap_start()
	toom3_multiply_digit_array(operand_a, operand_b, mut storage)
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert storage == expected
	assert remaining <= toom3_live_allocation_limit, 'toom3 retained ${remaining} allocations (${bytes} bytes)'
}
