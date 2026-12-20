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
