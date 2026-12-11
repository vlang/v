// vtest vflags: -std=gnu11 -c-extensions=iso
module main

fn test_c_std_with_iso_extension_override() {
	$if c_std == 'c11' {
		assert true
	} $else {
		assert false, '-c-extensions=iso should make gnu11 report c11'
	}
}
