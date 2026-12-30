type Id = int
type OtherId = int
type Name = string

fn kind[T](_ T) string {
	return T.name
}

fn nested[T](item T) []string {
	x := 1
	items := [item]
	return [kind(item), kind(1), kind(int(1)), kind(x), kind[int](1), kind(items.first()),
		kind(OtherId(1)), kind('a')]
}

fn forwarded[T](item T) []string {
	wrapped := Box[T]{ val: item }
	items := [item]
	first := items.first()
	return [kind(wrapped.val), kind(first), kind(item), kind(1)]
}

fn from_array[T](items []T) []string {
	return [kind(items.first()), kind(items.last()), kind(items[0]), kind([1].first())]
}

fn array_kinds[T](item T) []string {
	return [kind(item), kind([1])]
}

fn test_nested_generic_call_keeps_plain_args_distinct_from_aliases() {
	assert array_kinds([Id(7)]) == ['[]Id', '[]int']
	assert forwarded(Id(7)) == ['Id', 'Id', 'Id', 'int']
	assert from_array([Id(7)]) == ['Id', 'Id', 'Id', 'int']
	assert nested(Id(7)) == ['Id', 'int', 'int', 'int', 'int', 'Id', 'OtherId', 'string']
	assert nested(Name('b')) == ['Name', 'int', 'int', 'int', 'int', 'Name', 'OtherId', 'string']
}

@[heap]
struct Box[T] {
	val T
}

fn box[T](val T) &Box[T] {
	return &Box[T]{
		val: val
	}
}

fn pair[T](item T) string {
	a := box(item)
	mut b := &Box[int]{ val: 0 }
	b = box(1)
	return '${a.val} ${b.val}'
}

fn test_nested_generic_call_returns_box_with_plain_type() {
	assert pair(Id(7)) == '7 1'
}
