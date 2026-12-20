module verify

// Declarations of one C function with different V types, implicit `f32` to
// `f64` widening and option or result payloads of struct types.

const signature_source = 'fn C.vtest_write(fd i32, buf voidptr, n u32) i32
fn C.vtest_write(fd i32, buf voidptr, n uint) isize
fn C.vtest_close(fd i32) i32
fn C.vtest_close(i32) i32
fn writes(fd i32) bool {
	n := C.vtest_write(fd, unsafe { nil }, 4)
	return true
}
fn reads(fd i32) bool {
	n := C.vtest_write(fd, unsafe { nil }, 4)
	return n == 4
}
fn closes(fd i32) i32 { return C.vtest_close(fd) + 1 }
fn widen(x f32) f64 { return half(x) }
fn half(x f64) f64 { return x / 2.0 }
struct P {
	x int
}
fn make(n int) !P {
	if n < 0 { return error("negative") }
	return P{ x: n }
}
fn use(n int) int {
	p := make(n) or { return 0 }
	return 1
}
'

fn signature_skip(program Program, name string) string {
	for skipped in program.skipped {
		if skipped.function_name == name { return skipped.reason }
	}
	return ''
}

fn test_c_declarations_merge_and_payloads_of_structs() ! {
	program := generate_partial('signatures.c.v', signature_source, 64)!
	for name in ['writes', 'closes', 'widen', 'half', 'make', 'use'] {
		assert signature_skip(program, name) == '', name
	}
	// The two declarations disagree on the result type, so it stays opaque.
	assert signature_skip(program, 'reads').contains('outside the verification model')
	// Both declarations of `C.vtest_close` return `i32`, which is modeled.
	assert program.obligations.any(it.function_name == 'closes' && it.description.contains('addition'))
}
