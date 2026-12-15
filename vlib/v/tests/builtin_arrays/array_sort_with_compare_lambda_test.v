struct SortLambdaPoint {
	x int
	y int
}

fn sort_lambda_generic[T](mut xs []T) {
	xs.sort_with_compare(|a, b| if *a < *b {
		-1
	} else if *a > *b {
		1
	} else {
		0
	})
}

fn test_sort_with_compare_lambda_derefs_arguments() {
	mut ps := [3, 1, 2]
	ps.sort_with_compare(|a, b| *a - *b)
	assert ps == [1, 2, 3]
}

fn test_sort_with_compare_lambda_captures_outer_local() {
	w := [5, 1, 3]
	mut ps := [0, 1, 2]
	ps.sort_with_compare(|a, b| w[*a] - w[*b])
	assert ps == [1, 2, 0]
}

fn test_sort_with_compare_lambda_on_struct_fields() {
	mut ps := [SortLambdaPoint{3, 1}, SortLambdaPoint{1, 2}, SortLambdaPoint{2, 0}]
	ps.sort_with_compare(|a, b| a.x - b.x)
	assert ps.map(it.x) == [1, 2, 3]
	sorted := ps.sorted_with_compare(|a, b| a.y - b.y)
	assert sorted.map(it.y) == [0, 1, 2]
}

fn test_sort_with_compare_lambda_with_if_and_match_body() {
	mut ps := [SortLambdaPoint{1, 3}, SortLambdaPoint{0, 5}, SortLambdaPoint{1, 2}]
	ps.sort_with_compare(|a, b| if a.x != b.x { a.x - b.x } else { a.y - b.y })
	assert ps == [SortLambdaPoint{0, 5}, SortLambdaPoint{1, 2}, SortLambdaPoint{1, 3}]
	mut ns := [3, 1, 2]
	ns.sort_with_compare(|a, b| match true {
		*a < *b { 1 }
		*a > *b { -1 }
		else { 0 }
	})
	assert ns == [3, 2, 1]
}

fn test_sort_lambda_with_if_body() {
	mut ps := [SortLambdaPoint{1, 3}, SortLambdaPoint{0, 5}, SortLambdaPoint{1, 2}]
	ps.sort(|a, b| if a.x != b.x { a.x < b.x } else { a.y < b.y })
	assert ps == [SortLambdaPoint{0, 5}, SortLambdaPoint{1, 2}, SortLambdaPoint{1, 3}]
}

fn test_sort_with_compare_lambda_in_generic_fn() {
	mut ints := [5, 2, 9]
	sort_lambda_generic(mut ints)
	assert ints == [2, 5, 9]
	mut floats := [3.5, 1.5]
	sort_lambda_generic(mut floats)
	assert floats == [1.5, 3.5]
}

struct AB {
	a int
	b int
}

fn (ab AB) value() int {
	return ab.a + ab.b
}

fn test_sort_with_method_call() {
	mut values := [AB{5, 6}, AB{3, 4}, AB{1, 2}]
	values.sort(a.value() < b.value())
	assert values[0] == AB{1, 2}
	assert values[1] == AB{3, 4}
	assert values[2] == AB{5, 6}
}

struct Info {
mut:
	fields []string
}

fn test_sort_with_fn_call() {
	mut info := Info{
		fields: ['aaa(', 'b(']
	}
	info.fields.sort(a.before('(').len < b.before('(').len)
	println(info.fields)
	assert info.fields == ['b(', 'aaa(']
}

interface Person {
	identify() int
}

struct Boy {}

fn (self Boy) identify() int {
	return 0
}

struct Girl {}

fn (self Girl) identify() int {
	return 1
}

fn test_sort_with_interface_method_call() {
	mut ppl := []Person{}
	ppl << &Girl{}
	ppl << Boy{}
	ppl[0].identify()
	ppl.sort(a.identify() < b.identify())
	assert ppl == [Person(Boy{}), Girl{}]
	println(ppl)
}

struct Point {
	x int
}

fn cmp_ints(a &int, b &int) int {
	return *a - *b
}

fn sorted_returned(a []int) []int {
	return a.sorted(a < b)
}

fn sorted_returned_lambda(a []int) []int {
	return a.sorted(|x, y| x > y)
}

fn sorted_returned_by_field(a []Point) []Point {
	return a.sorted(a.x > b.x)
}

fn sorted_returned_generic[T](a []T) []T {
	return a.sorted(a < b)
}

fn first_of(a []int) int {
	return a[0]
}

fn maybe(n int) ?int {
	return if n > 0 { n } else { none }
}

fn test_sorted_as_return_value() {
	assert sorted_returned([3, 1, 2]) == [1, 2, 3]
	assert sorted_returned_lambda([3, 1, 2]) == [3, 2, 1]
	assert sorted_returned_by_field([Point{1}, Point{3}, Point{2}]) == [
		Point{3},
		Point{2},
		Point{1},
	]
	assert sorted_returned_generic(['b', 'c', 'a']) == ['a', 'b', 'c']
	assert sorted_returned_generic([2.5, 0.5, 1.5]) == [0.5, 1.5, 2.5]
}

fn test_sorted_as_call_argument() {
	a := [5, 2, 1, 9, 8]
	assert first_of(a.sorted(a > b)) == 9
	assert first_of(a.sorted_with_compare(cmp_ints)) == 1
	// A temporary queued earlier in the same statement must stay outside the sort.
	assert (maybe(1) or { 0 }) + first_of(a.sorted(a < b)) == 2
}

fn test_sorted_with_compare_lambda_deref() {
	a := [5, 2, 1, 9, 8]
	assert a.sorted_with_compare(|x, y| *x - *y) == [1, 2, 5, 8, 9]
	assert first_of(a.sorted_with_compare(|x, y| *y - *x)) == 9
	mut b := a.clone()
	b.sort_with_compare(|x, y| *x - *y)
	assert b == [1, 2, 5, 8, 9]
}

struct Entry {
	name string
}

fn compare_entries(a &Entry, b &Entry) int {
	return compare_strings(a.name, b.name)
}

fn test_array_append_sorted_with_compare() {
	groups := {
		'x': [Entry{'b'}, Entry{'a'}]
	}
	mut sorted := []Entry{}
	sorted << groups['x'].sorted_with_compare(compare_entries)
	assert sorted.map(it.name) == ['a', 'b']
	mut nums := []int{}
	nums << [3, 1, 2].sorted_with_compare(fn (a &int, b &int) int {
		return *a - *b
	})
	assert nums == [1, 2, 3]
}

struct Num {
	value int
}

fn (a Num) < (b Num) bool {
	return a.value < b.value
}

fn test_sort_lt_overloaded_struct_array() {
	mut arr := []Num{}
	arr << Num{
		value: 10
	}
	arr << Num{
		value: 5
	}
	arr << Num{
		value: 7
	}
	arr.sort()
	assert arr[0].value == 5
}

struct Child {
	f f64
}

struct Parent {
	child Child
	name  string
}

fn (p Parent) < (p1 Parent) bool {
	return p.name < p1.name
}

fn test_sorting_by_different_criteria_in_same_function() {
	mut arr := [
		Parent{Child{0.2}, 'def'},
		Parent{Child{0.1}, 'xyz'},
		Parent{Child{0.3}, 'abc'},
	]
	assert arr[0].name == 'def'
	arr.sort(a.name < b.name)
	// println(arr)
	assert arr[0].name == 'abc'
	// println(arr)
	arr.sort(a.child.f < b.child.f)
	assert arr[0].name == 'xyz'
	arr.sort(a < b)
	assert arr[0].name == 'abc'
	arr.sort(a > b)
	assert arr[0].name == 'xyz'
}

struct Container {
mut:
	name string
}

fn test_array_sort_by_references() {
	mut a := []&Container{}

	a << &Container{
		name: 'a'
	}
	a << &Container{
		name: 'b'
	}
	a << &Container{
		name: 'c'
	}
	a << &Container{
		name: 'd'
	}
	a << &Container{
		name: 'e'
	}

	a.sort(a.name > b.name)
	println(a)
	assert a[0].name == 'e'
	assert a[1].name == 'd'
	assert a[2].name == 'c'
	assert a[3].name == 'b'
	assert a[4].name == 'a'
}

struct Thing {
mut:
	a  int = 2
	b  int = 4
	av int
}

fn (mut t Thing) average() int {
	t.av = (t.a + t.b) / 2
	return t.av
}

struct Things {
mut:
	items []&Thing
}

fn (mut t Things) sort() {
	t.items.sort_with_compare(fn (mut a &Thing, mut b &Thing) int {
		if a.average() > b.average() {
			return 1
		} else if a.average() < b.average() {
			return -1
		}
		return 0
	})
}

fn test_sort_compare_fn_with_mut_ref_param() {
	mut t := Things{}
	t.items << &Thing{2, 4, 0}
	t.items << &Thing{5, 7, 0}
	t.items << &Thing{1, 2, 0}
	t.sort()
	println(t)
	assert t.items.len == 3
	assert t.items[0] == &Thing{1, 2, 1}
	assert t.items[1] == &Thing{2, 4, 3}
	assert t.items[2] == &Thing{5, 7, 6}
}
