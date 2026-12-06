module main

import tree

@[manualfree]
fn check_imported_recursive_equality() {
	a_parts := ['le', 'af']
	b_parts := ['l', 'eaf']
	a_name := a_parts.join('')
	b_name := b_parts.join('')
	defer {
		unsafe {
			a_name.free()
			b_name.free()
			a_parts.free()
			b_parts.free()
		}
	}
	a := tree.make(7, a_name)
	b := tree.make(7, b_name)
	c := tree.make(8, 'leaf')
	d := tree.make(7, 'other')
	defer {
		unsafe {
			a.children.free()
			b.children.free()
			c.children.free()
			d.children.free()
		}
	}
	assert a == b
	assert tree.equal(a, b)
	assert a != c
	assert a != d
}
