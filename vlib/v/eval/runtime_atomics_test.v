module eval

fn test_eval_atomic_load_store_exchange_and_compare_exchange() {
	mut e := create()
	e.run_text('
fn main() {
	mut count := u32(4)
	assert C.atomic_load_u32(&count) == 4
	assert C.atomic_fetch_add_u32(&count, u32(3)) == 4
	assert count == 7
	mut expected := u32(5)
	assert !C.atomic_compare_exchange_strong_u32(&count, &expected, u32(9))
	assert expected == 7
	assert count == 7
	assert C.atomic_compare_exchange_strong_u32(&count, &expected, u32(9))
	assert count == 9
	assert expected == 7
	assert C.atomic_exchange_u32(&count, u32(2)) == 9
	C.atomic_store_u32(&count, u32(0xffffffff))
	assert C.atomic_fetch_add_u32(&count, u32(1)) == u32(0xffffffff)
	assert count == 0
}
') or { panic(err) }
}

fn test_eval_atomic_pointer_round_trip() {
	mut e := create()
	e.run_text('
struct Item { value int }
fn main() {
	first := &Item{value: 3}
	second := &Item{value: 8}
	mut pointer := first
	C.atomic_store_u64(voidptr(&pointer), u64(voidptr(second)))
	assert pointer.value == 8
	loaded := unsafe { &Item(voidptr(C.atomic_load_u64(voidptr(&pointer)))) }
	assert loaded == second
	mut expected := u64(voidptr(first))
	assert !C.atomic_compare_exchange_strong_u64(voidptr(&pointer), &expected, u64(voidptr(first)))
	assert expected == u64(voidptr(second))
	assert C.atomic_compare_exchange_strong_u64(voidptr(&pointer), &expected, u64(voidptr(first)))
	assert pointer == first
}
') or { panic(err) }
}

fn test_eval_runtime_integer_widths_and_unsigned_operations() {
	mut e := create()
	e.run_text('
fn main() {
	large := u64(0xffffffffffffffff)
	assert large > u64(1)
	assert large / u64(3) == u64(6148914691236517205)
	assert large >> 63 == u64(1)
	assert u64(0x8000000000000000) * u64(2) == u64(0)
	assert u32(0xffffffff) + u32(1) == u32(0)
	assert u8(257) == 1
	assert i8(255) == -1
	assert large.str() == "18446744073709551615"
}
') or { panic(err) }
}

fn test_eval_atomic_width_is_independent_of_raw_pointer_type() {
	mut e := create()
	e.run_text('
struct Item { value int }
fn main() {
	unsafe {
		raw := malloc(16)
		words := &u32(raw)
		words[0] = u32(0x12345678)
		assert C.atomic_load_u32(raw) == u32(0x12345678)
		C.atomic_store_u32(raw, u32(0xabcdef01))
		assert words[0] == u32(0xabcdef01)
		assert C.atomic_fetch_add_u32(raw, u32(0x543210ff)) == u32(0xabcdef01)
		assert words[0] == 0
		expected := malloc(8)
		(&u32(expected))[0] = u32(3)
		assert !C.atomic_compare_exchange_strong_u32(raw, expected, u32(7))
		assert (&u32(expected))[0] == 0
		assert C.atomic_compare_exchange_strong_u32(raw, expected, u32(7))
		assert words[0] == 7
		C.atomic_store_u64(raw, u64(0x123456789abcdef0))
		assert C.atomic_load_u64(raw) == u64(0x123456789abcdef0)
		assert (&u64(raw))[0] == u64(0x123456789abcdef0)
		item := &Item{value: 9}
		C.atomic_store_ptr(raw, voidptr(item))
		loaded := &Item(C.atomic_load_ptr(raw))
		assert loaded == item
		assert loaded.value == 9
		free(expected)
		free(raw)
	}
}
') or { panic(err) }
}
