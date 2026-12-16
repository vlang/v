// vtest vflags: -gc none -autofree -d track_heap -nocache
module main

#include "@VEXEROOT/vlib/v/tests/testdata/autofree_map_key_heap_tracking.h"

fn C.map_key_heap_start()
fn C.map_key_heap_stop() int

// These functions build their result over a buffer that they allocate themselves, so the
// caller owns it just like the result of a concatenation.
fn buffer_key(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	for i in 0 .. n {
		unsafe {
			buf[i] = `x`
		}
	}
	unsafe {
		buf[n] = 0
	}
	return unsafe { buf.vstring_with_len(n) }
}

fn tos_key(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `y`, n)
		buf[n] = 0
	}
	return unsafe { tos(buf, n) }
}

fn forwarded_key(n int) string {
	return buffer_key(n)
}

// A string over storage that the function does not allocate stays borrowed. Freeing it
// after a map set would release a literal or another string's buffer.
fn view_key(s string) string {
	return unsafe { tos(s.str, 2) }
}

fn static_key() string {
	return unsafe { tos2(c'static') }
}

fn fill_map() int {
	mut m := map[string]int{}
	m[buffer_key(3)] = 1
	m[tos_key(4)] = 2
	m[forwarded_key(5)] = 3
	m[view_key('abcdef')] = 4
	m[static_key()] = 5
	local := buffer_key(6)
	m[local] = 6
	assert m['xxx'] == 1
	assert m['yyyy'] == 2
	assert m['xxxxx'] == 3
	assert m['ab'] == 4
	assert m['static'] == 5
	assert m['xxxxxx'] == 6
	return m.len
}

struct PtrHolder {
mut:
	data voidptr
}

fn (mut h PtrHolder) keep(p &u8) {
	h.data = p
}

// The buffer escapes through a cast before the string is made over it.
fn (mut h PtrHolder) cast_escape(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `a`, n)
		buf[n] = 0
	}
	h.data = voidptr(buf)
	return unsafe { tos(buf, n) }
}

// A callee that takes the pointer by value can still keep it.
fn (mut h PtrHolder) call_escape(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `b`, n)
		buf[n] = 0
	}
	h.keep(buf)
	return unsafe { tos(buf, n) }
}

// Pointer arithmetic keeps the same allocation.
fn (mut h PtrHolder) arithmetic_escape(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `d`, n)
		buf[n] = 0
	}
	h.data = unsafe { buf + 0 }
	return unsafe { buf.vstring_with_len(n) }
}

// The fill and copy functions return their destination, which can be kept.
fn (mut h PtrHolder) fill_result_escape(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	h.data = unsafe { vmemset(buf, `g`, n) }
	unsafe {
		buf[n] = 0
	}
	return unsafe { tos(buf, n) }
}

fn (mut h PtrHolder) copy_result_escape(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	src := 'hhhhhhh'
	p := unsafe { C.memcpy(buf, src.str, n) }
	h.data = p
	unsafe {
		buf[n] = 0
	}
	return unsafe { buf.vstring_with_len(n) }
}

// A closure capture can keep the pointer after the function returns.
fn (mut h PtrHolder) closure_escape(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `f`, n)
		buf[n] = 0
	}
	keep := fn [buf] () voidptr {
		return voidptr(buf)
	}
	h.data = keep()
	return unsafe { tos(buf, n) }
}

// closure_baseline makes the same closure and keeps the same buffer, but returns a
// literal, so it measures what the closure itself leaves allocated.
fn (mut h PtrHolder) closure_baseline(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `f`, n)
		buf[n] = 0
	}
	keep := fn [buf] () voidptr {
		return voidptr(buf)
	}
	h.data = keep()
	return 'fff'
}

struct StrHolder {
mut:
	s string
}

// A second string over the same buffer shares it with the returned one.
fn (mut h StrHolder) second_string(n int) string {
	mut buf := unsafe { malloc_noscan(n + 1) }
	unsafe {
		vmemset(buf, `e`, n)
		buf[n] = 0
	}
	h.s = unsafe { buf.vstring_with_len(n) }
	return unsafe { buf.vstring_with_len(n) }
}

// The same name bound by a loop over borrowed pointers is not the allocated local.
fn sibling_binding(ptrs []&u8, fresh bool) string {
	if fresh {
		mut buf := unsafe { malloc_noscan(4) }
		unsafe {
			vmemset(buf, `c`, 3)
			buf[3] = 0
		}
		return unsafe { tos(buf, 3) }
	}
	for buf in ptrs {
		return unsafe { tos(buf, 3) }
	}
	return ''
}

fn set_ptr_holder_key(mut h PtrHolder, kind int) {
	mut m := map[string]int{}
	match kind {
		0 { m[h.cast_escape(3)] = 1 }
		1 { m[h.call_escape(3)] = 1 }
		2 { m[h.arithmetic_escape(3)] = 1 }
		3 { m[h.closure_escape(3)] = 1 }
		4 { m[h.closure_baseline(3)] = 1 }
		5 { m[h.fill_result_escape(3)] = 1 }
		else { m[h.copy_result_escape(3)] = 1 }
	}
	assert m.len == 1
}

fn ptr_holder_live(kind int) int {
	mut h := PtrHolder{}
	C.map_key_heap_start()
	set_ptr_holder_key(mut h, kind)
	live := C.map_key_heap_stop()
	assert unsafe { tos(&u8(h.data), 3) } == ['aaa', 'bbb', 'ddd', 'fff', 'fff', 'ggg', 'hhh'][kind]
	unsafe { free(h.data) }
	return live
}

fn set_str_holder_key(mut h StrHolder) {
	mut m := map[string]int{}
	m[h.second_string(3)] = 1
	assert m.len == 1
}

fn str_holder_live() int {
	mut h := StrHolder{}
	C.map_key_heap_start()
	set_str_holder_key(mut h)
	live := C.map_key_heap_stop()
	assert h.s == 'eee'
	return live
}

fn set_sibling_binding_key(ptrs []&u8) {
	mut m := map[string]int{}
	m[sibling_binding(ptrs, false)] = 1
	assert m.len == 1
}

fn sibling_binding_live() int {
	src := 'xyz'.clone()
	ptrs := [src.str]
	C.map_key_heap_start()
	set_sibling_binding_key(ptrs)
	live := C.map_key_heap_stop()
	assert src == 'xyz'
	return live
}

fn test_autofree_keeps_map_keys_over_escaped_buffers() {
	// Only the buffer that the holder keeps stays live; freeing the key would release it.
	for kind in [0, 1, 2, 5, 6] {
		assert ptr_holder_live(kind) == 1, 'case ${kind}'
	}
	// The first closure sets up shared closure storage, so warm it up, then compare with
	// a twin that returns a literal.
	ptr_holder_live(4)
	baseline := ptr_holder_live(4)
	assert ptr_holder_live(3) == baseline
	assert str_holder_live() == 1
	assert sibling_binding_live() == 0
}

fn test_autofree_frees_map_keys_built_over_own_buffers() {
	C.map_key_heap_start()
	count := fill_map()
	live := C.map_key_heap_stop()
	assert count == 6
	assert live == 0
}
