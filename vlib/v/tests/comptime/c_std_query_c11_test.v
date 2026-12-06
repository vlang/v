// vtest vflags: -std=c11
module main

fn test_c_std_with_strict_flag() {
	$if c_std == 'c11' {
		assert true
	} $else {
		assert false, 'c_std should be c11'
	}
}
