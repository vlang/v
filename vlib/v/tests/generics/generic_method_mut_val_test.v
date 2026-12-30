struct Point {
mut:
	n    int
	name string
}

struct Maker {}

fn (m Maker) describe[U](value U) string {
	return '${U.name}:${value}'
}

fn (m Maker) same[U](value U) U {
	return value
}

fn (m Maker) wrap[U](value U) []U {
	return [value]
}

fn (m Maker) pair[U](a U, b U) []U {
	return [a, b]
}

fn (m Maker) add[U](a U, b U) U {
	return a + b
}

fn (m Maker) describe_list[U](values []U) string {
	return '${U.name}:${values}'
}

fn (m Maker) describe_fixed[U](values [1]U) string {
	return '${U.name}:${values}'
}

fn (m &Maker) describe_with_reference_receiver[U](value U) string {
	return '${U.name}:${value}'
}

// only_int is rejected at compile time when `U` is inferred as another type, also by the
// check of the instances that runs before the tree is lowered.
fn (m Maker) only_int[U](value U) bool {
	$if U is int {
		return value > 0
	} $else {
		$compile_error('`U` is not an int')
	}
	return false
}

fn (m Maker) only_ints[U](values []U) bool {
	$if U is int {
		return values.len > 0
	} $else {
		$compile_error('`U` is not an int')
	}
	return false
}

fn only_int[U](value U) bool {
	$if U is int {
		return value > 0
	} $else {
		$compile_error('`U` is not an int')
	}
	return false
}

fn only_int_containers[U, M](values U, by_name M) bool {
	$if U is []int && M is map[string]int {
		return values.len == by_name.len
	} $else {
		$compile_error('`U` is not an []int or `M` is not a map[string]int')
	}
	return false
}

struct Holder[T] {
	value T
}

fn (h Holder[T]) describe_both[U](value U) string {
	return '${T.name},${U.name}:${value}'
}

fn test_for_mut_int_in_generic_method_calls() {
	m := Maker{}
	h := Holder[string]{'a'}
	mut list := [1, 2]
	mut seen := []string{}
	for mut x in list {
		seen << m.describe(x)
		seen << m.describe([x])
		seen << m.describe({
			'x': x
		})
		seen << m.describe_list([x])
		seen << m.describe_list([x, 5])
		seen << m.describe_fixed([x]!)
		seen << m.describe_with_reference_receiver(x)
		seen << h.describe_both(x)
		assert m.pair(x, 5) == [x, 5]
		assert m.pair(5, x)[1] == x
		assert m.add(x, 5) == x + 5
		assert m.wrap(x)[0] == x
		x = m.same(x) + 1
	}
	assert seen == ['int:1', '[]int:[1]', "map[string]int:{'x': 1}", 'int:[1]', 'int:[1, 5]', 'int:[1]',
		'int:1', 'string,int:1', 'int:2', '[]int:[2]', "map[string]int:{'x': 2}", 'int:[2]',
		'int:[2, 5]', 'int:[2]', 'int:2', 'string,int:2']
	assert list == [2, 3]
	for i, mut x in list {
		assert m.same(x) == i + 2
	}
}

fn test_for_mut_string_in_generic_method_calls() {
	m := Maker{}
	mut words := ['a' + 'a', 'b']
	for mut w in words {
		wrapped := m.wrap(w)
		assert wrapped[0].len == w.len
		assert wrapped == [w]
		assert m.add(w, 'c') == w + 'c'
		assert m.describe(w) == 'string:${w}'
		assert m.describe_list([w]) == "string:['${w}']"
		w = m.same(w) + 'z'
	}
	assert words == ['aaz', 'bz']
}

fn test_for_mut_struct_in_generic_method_calls() {
	m := Maker{}
	mut points := [Point{1, 'a'}, Point{2, 'b'}]
	for i, mut p in points {
		mut copies := m.wrap(p)
		assert copies[0].n == i + 1
		copies[0].n = 9
		assert p.n == i + 1
		mut other := m.same(p)
		other.n = 9
		assert p.n == i + 1
		assert m.describe(p).starts_with('Point:Point{')
		assert m.pair(p, Point{3, 'c'}).map(it.n) == [i + 1, 3]
		p = m.same(Point{4, 'd'})
	}
	assert points == [Point{4, 'd'}, Point{4, 'd'}]
	mut references := [&Point{1, 'a'}]
	for mut p in references {
		assert m.same(p).n == 1
		assert m.describe(p).starts_with('&Point:')
		assert m.describe_list([p]).starts_with('&Point:')
	}
}

fn test_for_mut_container_in_generic_method_calls() {
	m := Maker{}
	mut lists := [[1], [2, 3]]
	for mut x in lists {
		assert m.describe(x) == '[]int:${x}'
		assert m.describe_list(x) == 'int:${x}'
		assert m.wrap(x) == [x]
	}
	mut by_name := {
		'a': [1]
	}
	for _, mut x in by_name {
		assert m.describe(x) == '[]int:[1]'
		assert m.pair(x, [2]) == [[1], [2]]
	}
	mut fixed := [[1, 2]!, [3, 4]!]
	mut seen := []string{}
	for mut x in fixed {
		seen << m.describe(x)
		seen << m.describe_list([x])
	}
	assert seen == ['[2]int:[1, 2]', '[2]int:[[1, 2]]', '[2]int:[3, 4]', '[2]int:[[3, 4]]']
}

fn describe_all[T](mut list []T) []string {
	m := Maker{}
	mut seen := []string{}
	for mut x in list {
		seen << m.describe(x)
		seen << m.describe_list([x])
		assert m.wrap(x) == [x]
		assert m.pair(x, x).len == 2
	}
	return seen
}

fn test_for_mut_variable_in_generic_method_calls_of_a_generic_function() {
	mut ints := [1]
	assert describe_all(mut ints) == ['int:1', 'int:[1]']
	mut words := ['a']
	assert describe_all(mut words) == ['string:a', "string:['a']"]
}

fn test_mutable_capture_in_generic_method_calls() {
	m := Maker{}
	mut n := 3
	mut word := 'a' + 'b'
	mut point := Point{4, 'c'}
	f := fn [mut n, mut word, mut point, m] () {
		assert m.describe(n) == 'int:3'
		assert m.describe([n]) == '[]int:[3]'
		assert m.describe_list([n]) == 'int:[3]'
		assert m.pair(n, 5) == [3, 5]
		assert m.only_int(n)
		assert m.only_ints([n])
		assert only_int(n)
		n = m.same(n) + 1
		assert m.add(n, 1) == 5
		assert m.wrap(word)[0].len == 2
		assert m.describe(word) == 'string:ab'
		mut copies := m.wrap(point)
		copies[0].n = 9
		assert point.n == 4
		assert m.describe_list([point]).starts_with('Point:')
	}
	f()
}

fn test_checked_instances_have_the_type_of_the_value() {
	m := Maker{}
	mut list := [1, 2]
	for mut x in list {
		assert m.only_int(x)
		assert m.only_int(x)
		assert m.only_int(dump(x))
		assert m.only_ints([x])
		assert only_int(x)
		assert only_int(dump(x))
		assert only_int_containers([x], {
			'x': x
		})
	}
}

fn (m Maker) describe_option[U](value ?U) string {
	return if v := value { '${U.name}:${v}' } else { '${U.name}:none' }
}

fn describe_option[U](value ?U) string {
	return if v := value { '${U.name}:${v}' } else { '${U.name}:none' }
}

fn option_text(value ?string) string {
	return value or { 'none' }
}

fn option_name(value ?Point) string {
	p := value or { return 'none' }
	return p.name
}

fn option_sum(value ?[]int) int {
	list := value or { return -1 }
	mut sum := 0
	for x in list {
		sum += x
	}
	return sum
}

struct OptionHolder {
	value ?int
}

fn test_for_mut_option_as_option_argument() {
	m := Maker{}
	mut seen := []string{}
	mut numbers := [?int(5), ?int(none)]
	for mut x in numbers {
		seen << describe_option(x)
		seen << m.describe_option(x)
		mut copy := x
		seen << describe_option(copy)
		copy = x
		seen << describe_option(copy)
		holder := OptionHolder{
			value: x
		}
		seen << describe_option(holder.value)
		mut list := []?int{}
		list << x
		seen << describe_option(list[0])
	}
	assert seen == ['int:5', 'int:5', 'int:5', 'int:5', 'int:5', 'int:5', 'int:none', 'int:none',
		'int:none', 'int:none', 'int:none', 'int:none']
	mut by_name := {
		'a': ?string('b')
		'c': ?string(none)
	}
	mut texts := []string{}
	for _, mut x in by_name {
		texts << [option_text(x), describe_option(x)]
		x = 'd'
		texts << option_text(x)
	}
	assert texts == ['b', 'string:b', 'd', 'none', 'string:none', 'd']
	mut points := [?Point(Point{1, 'a'}), ?Point(none)]
	mut names := []string{}
	for mut x in points {
		names << option_name(x)
	}
	assert names == ['a', 'none']
	mut lists := [?[]int([1, 2]), ?[]int(none)]
	mut sums := []int{}
	for mut x in lists {
		sums << option_sum(x)
	}
	assert sums == [3, -1]
}
