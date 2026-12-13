module ma

// The header of this C struct is not part of this build, and nothing calls the function
// that uses it, so the generated C must not refer to the struct or its member.
$if anon_member_copy_missing_header ? {
	#include "anon_member_copy_missing.h"
}

@[typedef]
pub struct C.ma_missing_thing {
pub mut:
	m struct {
	pub mut:
		a i32
	}
}

// missing_thing_value reads a member of the C struct whose header is missing.
pub fn missing_thing_value() i32 {
	mut thing := C.ma_missing_thing{}
	return thing.m.a
}
