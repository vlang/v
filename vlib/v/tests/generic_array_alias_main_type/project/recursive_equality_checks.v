module main

import tree

fn check_imported_recursive_equality() {
	a := tree.make(7, ['le', 'af'].join(''))
	b := tree.make(7, ['l', 'eaf'].join(''))
	assert a == b
	assert tree.equal(a, b)
	assert a != tree.make(8, 'leaf')
	assert a != tree.make(7, 'other')
}
