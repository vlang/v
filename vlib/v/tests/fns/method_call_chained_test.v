module main

// for issue 20395
// Phenomenon: cgen brackets are asymmetric in chained method calls.
fn test_last_after_split() {
	mut path := 'hello/file.txt'
	extension := path.split('.').last()
	assert extension == 'txt'
}

fn test_method_call_chained_multiline() {
	mut s := ' a b '
	// vfmt off
	s = s. trim_space().
		replace(' ', '').
		to_upper()
	// vfmt on
	assert s == 'AB'
}
