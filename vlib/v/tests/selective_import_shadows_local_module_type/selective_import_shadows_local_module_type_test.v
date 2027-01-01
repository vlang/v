module main

import other

// Issue #39208: a selective import of one file wins over a same-named type declared in
// another file of the module, for bare and generic uses, while the declaring file keeps its own.
fn test_selective_import_shadows_type_of_another_file() {
	k, text, same := other.show()
	assert k == 'imported'
	assert text == 'imported!'
	assert same
	assert other.f() == 9
	assert other.show_generic() == 'imported'
	assert other.show_embed() == 'imported'
}
