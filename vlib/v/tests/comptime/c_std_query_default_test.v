module main

fn test_c_std_defaults_to_gnu11() {
	$if c_std == 'gnu11' {
		assert true
	} $else {
		assert false, 'c_std should default to gnu11'
	}
}
