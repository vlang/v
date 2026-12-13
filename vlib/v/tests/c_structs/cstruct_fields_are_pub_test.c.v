module main

#include "@VMODROOT/testdata/pub_fields.h"

// The V-side declaration of a C struct is descriptive: its fields are public
// even without a `pub:` section, so V code can read, write and print them.
@[typedef]
struct C.PubFields {
	width     int
	height    int
	user_data voidptr
}

// Context aliases the C struct, so its generated str() shows the alias name
// followed by the C struct and its fields.
type Context = C.PubFields

fn test_c_struct_fields_are_pub() {
	mut fields := &C.PubFields{
		width:     512
		height:    512
		user_data: unsafe { nil }
	}
	assert fields.width == 512
	assert fields.height == 512
	assert fields.user_data == unsafe { nil }
	fields.width = 1024
	assert fields.width == 1024

	context := &Context{
		width:  fields.width
		height: fields.height
	}
	assert context.width == 1024
	assert context.height == 512
	assert context.str().starts_with('Context(C.PubFields{')
}
