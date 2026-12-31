module os

@[manualfree]
fn test_join_path_single_releases_scratch_and_replaced_strings() {
	a := join_path_single('a', 'b')
	b := join_path_single('', './foo')
	c := join_path_single('', './')
	d := join_path_single('a/', '')
	defer {
		unsafe {
			a.free()
			b.free()
			c.free()
			d.free()
		}
	}
	$if windows {
		assert a == 'a\\b'
	} $else {
		assert a == 'a/b'
	}
	assert b == 'foo'
	assert c == '.'
	assert d == 'a'
}
