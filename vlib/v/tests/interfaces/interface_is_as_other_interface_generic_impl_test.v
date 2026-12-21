// A generic struct instance boxed into one interface is also an implementer of the
// other interfaces it satisfies, so `is` and `as` from the first to them work.
interface Drawer {
	draw() string
}

interface Named {
	name() string
}

interface Gen[T] {
	draw() T
}

struct ListGen[T] {}

fn (g ListGen[T]) draw() string {
	return 'd'
}

fn (g ListGen[T]) name() string {
	return 'listgen'
}

struct IntGen {}

fn (g IntGen) draw() int {
	return 1
}

fn (g IntGen) name() string {
	return 'intgen'
}

struct Opaque[T] {}

fn (o Opaque[T]) draw() string {
	return 'o'
}

fn test_is_and_as_from_a_plain_interface() {
	h := Drawer(ListGen[string]{})
	assert h is Named
	if h is Named {
		assert h.name() == 'listgen'
	}
	assert (h as Named).name() == 'listgen'
}

fn test_is_and_as_from_a_generic_interface() {
	g := Gen[int](IntGen{})
	assert g is Named
	assert (g as Named).name() == 'intgen'
	h := Gen[string](ListGen[int]{})
	assert h is Named
	assert (h as Named).name() == 'listgen'
}

fn test_an_instance_without_the_methods_is_not_the_other_interface() {
	o := Drawer(Opaque[int]{})
	assert o !is Named
}
