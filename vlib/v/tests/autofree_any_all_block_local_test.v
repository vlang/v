// vtest vflags: -autofree -gc none

// The loop that -autofree generates for any() and all() must not free the
// locals of a block that comes after it (#34799). The blocks below keep their
// local alive past its last use and fall through, so it is dropped at block end.
fn join_all(words []string, name string) string {
	mut out := ''
	if words.all(it.len > 0) {
		s := name + 'x'
		out += s
	}
	return out
}

fn join_any(words []string, name string) string {
	mut out := ''
	if words.any(it.len > 3) {
		s := name + 'y'
		out += s
	}
	return out
}

fn join_stored_any(words []string, name string) string {
	mut out := ''
	ok := words.any(it.len > 3)
	if ok {
		s := name + 'z'
		out += s
	}
	return out
}

fn join_stored_all(words []string, name string) string {
	mut out := ''
	ok := words.all(it.len > 0)
	if ok {
		s := name + 'w'
		out += s
	}
	return out
}

fn test_any_all_before_block_with_local() {
	assert join_all(['a', 'b'], 'n') == 'nx'
	assert join_all(['', 'b'], 'n') == ''
	assert join_any(['', 'long'], 'n') == 'ny'
	assert join_any(['', 'b'], 'n') == ''
	assert join_stored_any(['', 'long'], 'n') == 'nz'
	assert join_stored_any(['a'], 'n') == ''
	assert join_stored_all(['a', 'b'], 'n') == 'nw'
	assert join_stored_all(['a', ''], 'n') == ''
}
