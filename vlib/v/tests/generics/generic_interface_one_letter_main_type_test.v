import onelettergen

// A main struct named like a generic parameter (`P`) is a concrete type in an
// imported module that declares no parameter `P`, so the library's generic
// structs boxed into its generic interface dispatch over it.
struct P {
	x int
}

struct PGen {}

fn (g PGen) draw(mut s onelettergen.Source) !P {
	return P{
		x: 1
	}
}

fn test_imported_generic_struct_over_one_letter_main_type_dispatches() {
	assert onelettergen.sample[P](PGen{})!.x == 1
	assert onelettergen.sample[int](onelettergen.constant[int](2))! == 2
	assert onelettergen.sample[P](onelettergen.constant[P](P{ x: 3 }))!.x == 3
}

fn test_imported_generic_smartcasts_error_over_one_letter_main_type() {
	assert onelettergen.retag[P](PGen{})!.x == 1
	onelettergen.retag[P](onelettergen.failing[P]()) or {
		assert err.msg() == 'exhausted after 2'
		return
	}
	assert false
}
