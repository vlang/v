type Test = []int

fn test_index() {
	mut t := Test([2, 4])
	assert t[1] == 4
	assert t == Test([2, 4])
	t << 6
	assert t == Test([2, 4, 6])
	t << Test([8, 10])
	assert t == Test([2, 4, 6, 8, 10])
}

type Ints = []int

fn (i Ints) slice(to int) Ints {
	return i[0..to]
}

fn test_array_of_alias_slice() {
	values := Ints([5, 7, 9])

	println(values.slice(2))
	assert values.slice(2) == Ints([5, 7])
}

@[heap]
struct Attribute {
mut:
	name  string
	value string
}

type AttributeStack = []&Attribute

fn test_array_of_alias_pop() {
	mut stack := AttributeStack([]&Attribute{})
	stack << &Attribute{'foo', 'bar'}
	ret := stack.pop()
	println(ret)
	assert ret.name == 'foo'
	assert ret.value == 'bar'
}
