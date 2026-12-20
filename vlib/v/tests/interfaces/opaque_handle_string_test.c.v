module main

#flag -I @DIR/testdata
#include "opaque_handle.h"

@[typedef]
struct C.OpaqueHandle {
	_ int
}

struct Holder {
	id     int
	handle &C.OpaqueHandle = unsafe { nil }
}

interface AnyValue {}

fn test_implicit_interface_printer_keeps_opaque_pointers_opaque() {
	values := [AnyValue(Holder{ id: 17 })]
	// The generated failure message and the explicit call use different printers.
	assert values == [AnyValue(Holder{ id: 17 })]
	text := values.str()
	assert text.contains('id: 17')
	assert text.contains('handle: &nil')
}

@[typedef]
struct C.CompleteHandle {
	_ int
}

fn C.make_complete_handle() C.CompleteHandle
fn C.complete_handle_calls() int

fn test_formatting_a_complete_c_value_preserves_receiver_calls() {
	before := C.complete_handle_calls()
	a := C.make_complete_handle().str()
	assert a.len > 0
	assert C.complete_handle_calls() == before + 1
	b := '${C.make_complete_handle()}'
	assert b == a
	assert C.complete_handle_calls() == before + 2
}
