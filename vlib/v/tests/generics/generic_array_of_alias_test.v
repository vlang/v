import datatypes

type Distance = int

struct Foo {
	field datatypes.LinkedList[Distance]
}

fn test_generic_array_of_alias() {
	foo := Foo{}
	println(foo)
	assert '${foo.field}' == '[]'
}

type Distances = []Distance

type InferredTypes = []string

fn (mut r InferredTypes) record[T](_ T) {
	r << T.name
}

fn (mut r InferredTypes) visit[T](items T) {
	for item in items { r.record(item) }
	for _, item in items { r.record(item) }
}

fn test_generic_loops_preserve_array_alias_element_type() {
	mut recorder := InferredTypes{}
	recorder.visit(Distances([Distance(1)]))
	assert recorder == ['Distance', 'Distance']
}
