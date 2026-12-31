type IntArray = []int

fn test_alias_array_method() {
	mut arr := IntArray([0, 1, 2, 3])
	res := arr.filter(it > 0)
	assert res == IntArray([1, 2, 3])

	assert arr.first() == 0
	assert arr.last() == 3
	arr.pop()
	assert arr == IntArray([0, 1, 2])

	arr2 := arr.map(it)
	assert arr2 == [0, 1, 2]

	assert arr.any(it > 0)
	assert !arr.all(it > 0)

	arr.sort(a > b)
	assert arr == IntArray([2, 1, 0])
	arr.sort()
	assert arr == IntArray([0, 1, 2])

	assert arr.contains(1)
}

struct Named {
	name string
}

type NamedArray = []Named

fn double(n int) int {
	return n * 2
}

fn last_plus_one(arr IntArray) int {
	return arr.last() + 1
}

fn test_alias_array_method_results_have_the_element_type() {
	mut arr := IntArray([1, 4, 7, 9])
	assert last_plus_one(arr) == 10
	assert double(arr.first() + 1) == 4
	assert double(arr.last() + 1) == 20
	assert double(arr.pop() + 1) == 20
	assert double(arr.pop_left() + 1) == 4
	assert double(arr.reverse()[0] + 1) == 16
	assert double(arr.repeat(2)[3] + 1) == 16
	assert double(arr.clone()[0] + 1) == 10

	named := NamedArray([Named{'a'}, Named{'bc'}])
	assert double(named.first().name.len) == 2
	assert double(named.last().name.len) == 4
}
