// vtest vflags: -std=c11 -c-extensions=gnu
module main

fn test_c_std_with_gnu_extension_override() {
	$if c_std == 'gnu11' {
		assert true
	} $else {
		assert false, '-c-extensions=gnu should make c11 report gnu11'
	}
}
