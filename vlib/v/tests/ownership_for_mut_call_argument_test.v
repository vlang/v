// vtest vflags: -d ownership
// A `for mut` variable is stored as a pointer to the element. The clone of the element that a
// call takes by value must read the element, not the variable's own storage.
struct Item {
mut:
	values []int
	name   string
}

struct Maker {}

fn (m Maker) wrap[U](value U) []U {
	return [value]
}

fn (m Maker) count(values []int) int {
	return values.len
}

fn type_and_value[T](value T) string {
	return '${T.name}:${value}'
}

fn same[T](value T) T {
	return value
}

fn text(values []int) string {
	return '${values}'
}

fn joined(a []int, b []int) string {
	return '${a}${b}'
}

fn entries(values map[string]int) string {
	return '${values}'
}

fn item_text(item Item) string {
	return '${item.name}${item.values}'
}

fn test_for_mut_array_as_call_argument() {
	m := Maker{}
	mut lists := [[7], [8, 9]]
	mut seen := []string{}
	for mut x in lists {
		seen << text(x)
		seen << joined(x, x)
		seen << type_and_value(x)
		assert m.count(x) == x.len
		assert m.wrap(x)[0].len == x.len
		before := same(x)
		x << 1
		assert before.len == x.len - 1
		seen << text(x)
	}
	assert seen == ['[7]', '[7][7]', '[]int:[7]', '[7, 1]', '[8, 9]', '[8, 9][8, 9]', '[]int:[8, 9]',
		'[8, 9, 1]']
	assert lists == [[7, 1], [8, 9, 1]]
}

fn test_for_mut_map_and_struct_as_call_argument() {
	mut maps := [{
		'a': 1
	}]
	for mut x in maps {
		assert entries(x) == "{'a': 1}"
		assert type_and_value(x) == "map[string]int:{'a': 1}"
	}
	mut items := [Item{[1], 'a' + 'b'}]
	for mut x in items {
		assert item_text(x) == 'ab[1]'
		assert same(x).values == [1]
		x.values << 2
		assert item_text(x) == 'ab[1, 2]'
	}
	mut words := ['a' + 'b']
	for mut x in words {
		assert type_and_value(x) == 'string:ab'
	}
	mut by_name := {
		'k': [1]
	}
	for _, mut x in by_name {
		assert text(x) == '[1]'
		assert type_and_value(x) == '[]int:[1]'
	}
}

fn test_for_mut_array_stored_elsewhere() {
	mut lists := [[7]]
	mut kept := [][]int{}
	for mut x in lists {
		kept << x
		row := [x]
		x << 1
		assert row == [[7]]
	}
	assert kept == [[7]]
	assert lists == [[7, 1]]
}
