import maps { filter, flat_map, from_array, grow, invert, merge, merge_in_place, to_array, to_map }

interface TestValue {
	value() string
}

struct TestValueImpl {
	raw string
}

fn (v TestValueImpl) value() string {
	return v.raw
}

fn test_filter() {
	m1 := {
		0: 'ab'
		1: 'bc'
		2: 'cd'
		3: 'de'
		4: 'ef'
		5: 'fg'
	}
	assert filter(m1, fn (k int, v string) bool {
		return k % 2 == 0
	}) == {
		0: 'ab'
		2: 'cd'
		4: 'ef'
	}
	assert filter(m1, fn (k int, v string) bool {
		return v.contains('b') || v.contains('c')
	}) == {
		0: 'ab'
		1: 'bc'
		2: 'cd'
	}
}

fn test_to_array() {
	m1 := {
		`a`: 'bc'
		`d`: 'ef'
		`g`: 'hi'
	}
	assert to_array(m1, fn (k rune, v string) string {
		return '${k}${v}'
	}) == ['abc', 'def', 'ghi']
}

fn test_helpers_with_interface_map_values() {
	m1 := {
		'a': TestValue(TestValueImpl{'bc'})
		'd': TestValue(TestValueImpl{'ef'})
		'g': TestValue(TestValueImpl{'hi'})
	}
	filtered := filter(m1, fn (k string, v TestValue) bool {
		return k == 'a' || v.value() == 'ef'
	})
	assert filtered.len == 2
	assert filtered['a'].value() == 'bc'
	assert filtered['d'].value() == 'ef'
	assert to_array(m1, fn (k string, v TestValue) string {
		return '${k}${v.value()}'
	}) == ['abc', 'def', 'ghi']
	assert flat_map[string, TestValue, string](m1, fn (k string, v TestValue) []string {
		return [k, v.value()]
	}) == ['a', 'bc', 'd', 'ef', 'g', 'hi']
	assert to_map[string, TestValue, string, string](m1, fn (k string, v TestValue) (string, string) {
		return k, v.value()
	}) == {
		'a': 'bc'
		'd': 'ef'
		'g': 'hi'
	}
}

fn test_flat_map() {
	m1 := {
		1: [2, 3]
		4: [5, 6]
		7: [8, 9]
	}
	assert flat_map[int, []int, int](m1, fn (k int, v []int) []int {
		mut a := [k]
		a << v
		return a
	}) == [1, 2, 3, 4, 5, 6, 7, 8, 9]
}

fn test_to_map() {
	m1 := {
		0: '0'
		1: '1'
		2: '2'
		3: '3'
		4: '4'
		5: '5'
	}
	assert to_map[int, string, string, int](m1, fn (k int, v string) (string, int) {
		return v, k
	}) == {
		'0': 0
		'1': 1
		'2': 2
		'3': 3
		'4': 4
		'5': 5
	}
}

fn test_invert() {
	m1 := {
		0: '0'
		1: '1'
		2: '2'
		3: '3'
		4: '4'
		5: '5'
	}
	assert invert(m1) == {
		'0': 0
		'1': 1
		'2': 2
		'3': 3
		'4': 4
		'5': 5
	}
}

fn test_from_array() {
	a1 := [
		'a',
		'b',
		'c',
		'd',
		'e',
		'f',
	]
	assert from_array(a1) == {
		0: 'a'
		1: 'b'
		2: 'c'
		3: 'd'
		4: 'e'
		5: 'f'
	}
}

fn test_merge_in_place() {
	mut m1 := {
		'abc': 'def'
		'aa':  'bb'
	}
	m2 := {
		'xyz': 'zyx'
		'aa':  'dd'
	}
	merge_in_place(mut m1, m2)
	assert m1 == {
		'abc': 'def'
		'aa':  'dd'
		'xyz': 'zyx'
	}
	assert m2 == {
		'xyz': 'zyx'
		'aa':  'dd'
	}

	mut im1 := {
		11: 22
		33: 44
	}
	im2 := {
		55: 66
		33: 999
	}
	merge_in_place(mut im1, im2)
	assert im1 == {
		11: 22
		33: 999
		55: 66
	}
	assert im2 == {
		55: 66
		33: 999
	}
}

fn test_merge() {
	m1 := {
		'abc': 'def'
		'aa':  'bb'
	}
	m2 := {
		'xyz': 'zyx'
		'aa':  'dd'
	}
	res := merge(m1, m2)
	assert res == {
		'abc': 'def'
		'aa':  'dd'
		'xyz': 'zyx'
	}
	assert m1 == {
		'abc': 'def'
		'aa':  'bb'
	}
	assert m2 == {
		'xyz': 'zyx'
		'aa':  'dd'
	}

	mut im1 := {
		11: 22
		33: 44
	}
	im2 := {
		55: 66
		33: 999
	}
	ires := merge(im1, im2)
	assert im1 == {
		11: 22
		33: 44
	}
	assert im2 == {
		55: 66
		33: 999
	}
	assert ires == {
		11: 22
		33: 999
		55: 66
	}
}

struct FlatMapEntry {
	key   string
	count int
}

fn test_flat_map_infers_struct_array_callback_result() {
	counts := {
		'10': 3
		'20': 1
		'30': 2
	}
	mut entries := flat_map(counts, fn (key string, count int) []FlatMapEntry {
		return [FlatMapEntry{key, count}]
	})
	entries.sort(a.count > b.count)
	assert entries.len == 3
	assert entries[0] == FlatMapEntry{'10', 3}
	assert entries[1] == FlatMapEntry{'30', 2}
	assert entries[2] == FlatMapEntry{'20', 1}
}

fn test_grow() {
	mut m := map[string]int{}
	grow(mut m, 100)
	assert m.len == 0
	for i in 0 .. 100 {
		m['k${i}'] = i
	}
	assert m.len == 100
	// Growing a non-empty map keeps its entries.
	grow(mut m, 100)
	assert m.len == 100
	assert m['k42'] == 42
	// Non-positive n is a no-op.
	grow(mut m, 0)
	grow(mut m, -1)
	assert m.len == 100
}

fn test_main() {
	// mmm map declaration as mutable
	mut mmm := map[string]map[string]int{}

	// adding values to the map mmm
	mmm['greet'] = {
		'hello': 0
	}
	mmm['place'] = {
		'world': 1
	}
	mmm['color']['orange'] = 2

	// printing the map mmm
	assert mmm.str() == "{'greet': {'hello': 0}, 'place': {'world': 1}, 'color': {'orange': 2}}"

	// mmm2 map declaration as const
	mmm2 := {
		'name': {
			'Diego': 3
		}
	}

	// printing the map mmm2
	assert mmm2.str() == "{'name': {'Diego': 3}}"

	// Using the maps module functions
	// use of maps.merge is commented but its behavior is the same as merge_in_place
	// mmm = maps.merge(mmm, mmm2)
	maps.merge_in_place(mut mmm, mmm2)

	// printing again mmm to the standard output
	assert mmm.str() == "{'greet': {'hello': 0}, 'place': {'world': 1}, 'color': {'orange': 2}, 'name': {'Diego': 3}}"
}

fn test_counter_basic() {
	mut c := maps.new_counter[string]()
	c.inc('apple')
	c.add_many(['apple', 'pear', 'apple'])
	assert c.get('apple') == 3
	assert c.get('pear') == 1
	assert c.get('plum') == 0, 'missing keys count 0'
	assert c.total() == 4
	c.dec('apple')
	assert c.get('apple') == 2
}

fn test_counter_most_common() {
	mut c := maps.new_counter[string]()
	c.add_many(['a', 'b', 'a', 'c', 'a', 'b'])
	top := c.most_common(2)
	assert top.len == 2
	assert top[0].key == 'a' && top[0].count == 3
	assert top[1].key == 'b' && top[1].count == 2
	all := c.most_common(99)
	assert all.len == 3, 'more than size returns everything'
	assert c.most_common(0).len == 0, 'zero returns nothing'
}

fn test_default_map() {
	mut m := maps.new_default_map[string, []int](fn () []int {
		return []int{}
	})
	mut arr := m.get('k').clone()
	arr << 1
	arr << 2
	m.set('k', arr)
	assert *m.get('k') == [1, 2]
	assert m.len() == 1, 'factory must fire once per missing key'
	assert m.get_opt('missing') == none
	m.set('s', [9])
	assert *m.get('s') == [9]
}

struct DefaultFactoryCalls {
mut:
	count int
}

fn test_default_map_factory_is_lazy_and_called_once_per_key() {
	mut calls := &DefaultFactoryCalls{}
	mut m := maps.new_default_map[string, int](fn [mut calls] () int {
		calls.count++
		return calls.count
	})
	assert m.get_opt('a') == none
	assert calls.count == 0
	assert m.len() == 0
	assert *m.get('a') == 1
	assert *m.get('a') == 1
	assert calls.count == 1
	m.set('b', 99)
	assert *m.get('b') == 99
	assert calls.count == 1
	assert *m.get('c') == 2
	assert calls.count == 2
}

fn test_counter_most_common_descending_order() {
	mut c := maps.new_counter[string]()
	c.add_many(['a', 'b', 'b', 'c', 'c', 'c', 'd', 'd', 'd', 'd'])
	entries := c.most_common(4)
	assert entries.len == 4
	assert entries[0].key == 'd' && entries[0].count == 4
	assert entries[1].key == 'c' && entries[1].count == 3
	assert entries[2].key == 'b' && entries[2].count == 2
	assert entries[3].key == 'a' && entries[3].count == 1
	// most_common works on a copy and leaves the counter unchanged.
	assert c.get('d') == 4
	assert c.total() == 10
}

fn test_counter_most_common_empty() {
	c := maps.new_counter[int]()
	assert c.most_common(3).len == 0
}

fn test_default_map_get_opt_existing_key() {
	mut m := maps.new_default_map[string, int](fn () int {
		return -1
	})
	m.set('x', 7)
	if v := m.get_opt('x') {
		assert *v == 7
	} else {
		assert false, 'get_opt must return the stored value'
	}
	assert m.len() == 1
}

fn test_grow_panics_when_capacity_exceeds_max_u32() {
	$if x64 {
		mut m := map[string]int{}
		defer {
			message := recover() or { panic('expected a capacity overflow panic') }
			assert message == 'maps.grow: map capacity exceeds max_u32'
			assert m.len == 0
		}
		grow(mut m, int(max_u32) + 1)
	}
}

fn test_helpers_with_empty_maps() {
	empty := map[string]int{}
	assert filter(empty, fn (k string, v int) bool {
		return true
	}).len == 0
	assert to_array(empty, fn (k string, v int) string {
		return '${k}${v}'
	}).len == 0
	assert flat_map(empty, fn (k string, v int) []int {
		return [v]
	}).len == 0
	assert to_map(empty, fn (k string, v int) (int, string) {
		return v, k
	}).len == 0
	assert invert(empty).len == 0
	assert from_array([]int{}).len == 0
	assert merge(empty, empty).len == 0
	mut mutable_empty := empty.clone()
	merge_in_place(mut mutable_empty, empty)
	assert mutable_empty.len == 0
}

fn test_merge_clones_nested_map_values() {
	m1 := {
		'a': {
			'x': 1
		}
	}
	m2 := {
		'b': {
			'y': 2
		}
	}
	mut merged := merge(m1, m2)
	merged['b']['y'] = 99
	assert merged['b']['y'] == 99
	assert m2['b']['y'] == 2

	mut in_place := m1.clone()
	merge_in_place(mut in_place, m2)
	in_place['b']['y'] = 42
	assert in_place['b']['y'] == 42
	assert m2['b']['y'] == 2
}
