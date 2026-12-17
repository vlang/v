// vtest vflags: -autofree -gc none

// The loop that -autofree generates for any() and all() must not free the
// locals of a block that comes after it.
fn first_word(words []string, name string) string {
	if words.all(it.len > 0) {
		s := name + '-all'
		return s
	}
	if words.any(it.len > 3) {
		s := name + '-any'
		return s
	}
	return 'none'
}

fn test_any_all_before_block_with_local() {
	assert first_word(['a', 'b'], 'x') == 'x-all'
	assert first_word(['', 'long'], 'y') == 'y-any'
	assert first_word(['', 'b'], 'z') == 'none'
}
