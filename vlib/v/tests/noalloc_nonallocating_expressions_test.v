import sync.stdatomic

struct NoallocSpan {
	base &u8 = unsafe { nil }
	len  int
}

@[noalloc: strict]
fn noalloc_in_range(x int) bool { return x > 3 && x < 9 }

@[noalloc: strict]
fn noalloc_out_of_range(x int) bool { return x < 3 || x > 9 }

@[noalloc: strict]
fn noalloc_span_of(buf []u8) NoallocSpan {
	return NoallocSpan{ base: unsafe { &u8(buf.data) }, len: buf.len }
}

@[noalloc: strict]
fn noalloc_view_len(buf []u8) int {
	s := unsafe { tos(&u8(buf.data), buf.len) }
	return s.len
}

@[noalloc: strict]
fn noalloc_prefix(s string, n int) string { return unsafe { tos(s.str, n) } }

struct NoallocAddr {
	a u32
	b u64
}

@[noalloc]
fn noalloc_arith_and_addr(arr []u32, s &NoallocAddr, idx u32) &u32 {
	x := u64(idx) * 2 + 1
	_ = x
	p := unsafe { &arr[idx] }
	_ = p
	return &s.a
}

@[noalloc]
fn noalloc_cas(p &u64) bool {
	return stdatomic.compare_and_swap_u64(p, 0, 1)
}

fn test_noalloc_boolean_defaults_and_string_views() {
	buf := 'GET /users'.bytes()
	assert noalloc_in_range(5)
	assert !noalloc_in_range(2)
	assert noalloc_out_of_range(1)
	assert !noalloc_out_of_range(5)
	span := noalloc_span_of(buf)
	assert span.len == buf.len
	assert span.base == buf.data
	assert noalloc_view_len(buf) == buf.len
	assert noalloc_prefix('GET /users', 3) == 'GET'
	arr := [u32(1), 2, 3]
	s := NoallocAddr{ a: 7, b: 0 }
	assert unsafe { *(&arr[1]) } == 2
	assert noalloc_arith_and_addr(arr, &s, 0) == &s.a
	mut value := u64(0)
	assert noalloc_cas(&value)
	assert value == 1
}
