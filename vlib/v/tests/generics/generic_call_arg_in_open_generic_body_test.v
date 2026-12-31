// Inferring the type arguments of `show(...)` inside a generic function has to
// wait for the instance: the type of `x.attrs` is unknown while `T` is open.
struct Item {
	n     int
	tags  []string
	attrs map[string]string
}

struct Cell[T] {
	val T
}

fn (c Cell[T]) get() T {
	return c.val
}

fn show[T](v T) string {
	return '${v}'
}

fn attr[T](c Cell[T]) string {
	x := c.get()
	return show(x.attrs['k'])
}

fn attr_or[T](x T) string {
	return show(x.attrs['missing'] or { 'none' })
}

fn long_tags[T](x T) string {
	return show(x.tags.filter(it.len > 1))
}

fn sorted_tags[T](x T) string {
	return show(x.tags.sorted(a > b))
}

const item = Item{
	n:     1
	tags:  ['a', 'bc']
	attrs: {
		'k': 'v'
	}
}

fn test_string_index_as_argument_of_a_generic_call() {
	assert attr(Cell[Item]{item}) == 'v'
	assert attr_or(item) == 'none'
}

fn test_implicit_names_in_argument_of_a_generic_call() {
	assert long_tags(item) == "['bc']"
	assert sorted_tags(item) == "['bc', 'a']"
}
