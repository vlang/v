fn test_map_fn() {
	map1 := [3, 4, 6]
	assert map1.map(it * 2) == [6, 8, 12]
	shared map2 := [7, 9, 10]
	rlock map2 {
		assert map2.map(it * 2) == [14, 18, 20]
	}
}

fn test_map_literals_method_call() {
	a := 1 in {
		1: 1
	}.keys().map({
		1: 1
	}[it])

	println(a)
	assert a
}

fn test_map_items_map_interpolation() {
	m := {
		'a': '2'
		'b': '3'
	}
	assert '${m.values().map(it.int())}' == '[2, 3]'
	assert '${m.keys().map(it + '!')}' == "['a!', 'b!']"
	assert '${m.values().map(it)}' == "['2', '3']"
	assert '${m.values().map(it.int()).map(it * 2)}' == '[4, 6]'
	assert '${m.values().filter(it != '2').map(it.int())}' == '[3]'
	assert '${[1, 2].map(it * 2)}' == '[2, 4]'
	assert '${m.values()}' == "['2', '3']"
	assert '${map[string]string{}.values().map(it.int())}' == '[]'
}

fn test_main() {
	k := [10, 20, 30]
	println(k.map(it.hex()))
	dump(k.map(it.hex))
	a := k.map(it.hex)
	assert dump(a[0]()) == 'a'
	assert dump(a[1]()) == '14'
	assert dump(a[2]()) == '1e'
}

struct MapSelectorItem {
	n int
}

fn (i MapSelectorItem) label() string {
	return 'item${i.n}'
}

// A bound method value mapped from `it` is an element of the result, so the
// result prints as an array of functions instead of being read as `[]string`.
fn test_map_with_method_value_selector_keeps_fn_elements() {
	k := [10, 20, 30]
	assert k.map(it.hex).str() == '[fn () string, fn () string, fn () string]'
	items := [MapSelectorItem{1}, MapSelectorItem{2}]
	assert items.map(it.label).str() == '[fn () string, fn () string]'
	labels := items.map(it.label)
	assert labels[1]() == 'item2'
}
