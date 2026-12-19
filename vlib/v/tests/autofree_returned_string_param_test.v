// vtest vflags: -autofree
module main

// A function that returns its string parameter on one path and a new string on
// another gives the caller a copy of the parameter. Without it, the caller
// freed the argument and the result, which are the same string.
struct Id {
	schema string
	name   string
}

fn requote(s string) string {
	if s.to_upper() == s {
		return s
	}
	return '"${s}"'
}

fn (e Id) str() string {
	mut parts := []string{}
	if e.schema != '' {
		parts << requote(e.schema)
	}
	if e.name != '' {
		parts << requote(e.name)
	}
	return parts.join('.')
}

fn quote_local() (string, bool) {
	a := 'PUBLIC'.clone()
	b := requote(a)
	// The caller frees both, so they must not share a buffer.
	shared_buffer := unsafe { voidptr(a.str) == voidptr(b.str) }
	return '${a} ${b}', shared_buffer
}

fn test_returned_string_param() {
	id := Id{'PUBLIC'.clone(), 'foo'.clone()}
	assert id.str() == 'PUBLIC."foo"'
	assert id.str() == 'PUBLIC."foo"'
	assert id.schema == 'PUBLIC'
	quoted, shared_buffer := quote_local()
	assert quoted == 'PUBLIC PUBLIC'
	assert !shared_buffer
}
