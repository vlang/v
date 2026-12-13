#include <stdlib.h>
#include <string.h>

fn C.abs(x int) int

struct CFunctionValueHolder {
	cb fn (int) int = unsafe { nil }
}

fn c_function_value_apply(cb fn (int) int, value int) int {
	return cb(value)
}

fn test_c_function_values_keep_their_signature() {
	direct := C.abs
	assert direct(-3) == 3
	assert c_function_value_apply(C.abs, -4) == 4
	holder := CFunctionValueHolder{
		cb: C.abs
	}
	assert holder.cb(-5) == 5
}

fn test_receiver_named_like_its_c_function_value() {
	abs := CFunctionValueHolder{
		cb: C.abs
	}
	assert abs.cb(-6) == 6
	assert c_function_value_apply(abs.cb, -7) == 7
}

fn C.memset(dest voidptr, value int, count uint) voidptr

fn expression_byte_count(value uint) uint {
	return value
}

struct SizeReceiver {}

fn (receiver SizeReceiver) byte_count(value uint) uint {
	return value
}

fn test_sizeof_expression_in_function_arguments() {
	mut values := [20, 22]!
	pointer := unsafe { &values }
	assert expression_byte_count(sizeof(*pointer)) == sizeof([2]int)
	assert SizeReceiver{}.byte_count(sizeof(*pointer)) == sizeof([2]int)
	C.memset(unsafe { &values[0] }, 0, sizeof(*pointer))
	assert values == [0, 0]!
	assert expression_byte_count(sizeof(int)) == sizeof(int)
}
