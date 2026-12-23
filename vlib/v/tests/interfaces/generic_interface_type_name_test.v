// type_name() and type_idx() on a generic interface value report the concrete
// type it holds, as they do on a non-generic interface.
interface Gen[T] {
	draw() T
}

struct IntGen {}

fn (g IntGen) draw() int {
	return 1
}

struct OtherGen {}

fn (g OtherGen) draw() int {
	return 2
}

struct ListGen[T] {
	n int
}

fn (g ListGen[T]) draw() []T {
	return []T{len: g.n}
}

interface Plain {
	draw() int
}

fn type_name_of[T](g Gen[T]) string {
	return g.type_name()
}

fn type_idx_of[T](g Gen[T]) int {
	return g.type_idx()
}

fn test_generic_interface_type_name_and_idx() {
	g := Gen[int](IntGen{})
	assert g.type_name() == 'IntGen'
	assert g.type_idx() == typeof[IntGen]().idx
	assert g.type_idx() == Plain(IntGen{}).type_idx()
}

fn test_generic_interface_type_name_in_a_generic_function() {
	assert type_name_of[int](Gen[int](IntGen{})) == 'IntGen'
	assert type_idx_of[int](Gen[int](OtherGen{})) == typeof[OtherGen]().idx
}

fn test_generic_interface_type_name_with_several_implementers() {
	gens := [Gen[int](IntGen{}), Gen[int](OtherGen{})]
	assert gens.map(it.type_name()) == ['IntGen', 'OtherGen']
}

fn test_generic_interface_type_name_of_a_generic_struct_in_a_generic_function() {
	g := Gen[[]string](ListGen[string]{
		n: 2
	})
	assert type_name_of[[]string](g) == 'ListGen[string]'
}

// A generic struct implementer, read outside generic code.
fn test_generic_interface_type_name_of_a_generic_struct() {
	g := Gen[[]string](ListGen[string]{
		n: 2
	})
	assert g.type_name() == 'ListGen[string]'
	assert g.type_idx() == typeof[ListGen[string]]().idx
}
