type MapValue = int | map[string]int
type ArrayValue = int | []int

struct Box {
	value MapValue
}

fn test_smartcast_map_clone_in_if_and_match() {
	value := MapValue({
		'a': 1
	})
	mut options := if value is map[string]int { value.clone() } else { map[string]int{} }
	assert options.len == 1
	assert 'a' in options
	options['b'] = 2
	assert options == {
		'a': 1
		'b': 2
	}
	assert (value as map[string]int) == {
		'a': 1
	}
	matched := match value {
		map[string]int { value.clone() }
		else { map[string]int{} }
	}
	assert matched.len == 1
	assert matched == {
		'a': 1
	}
	box := Box{ value: value }
	from_field := if box.value is map[string]int { box.value.clone() } else { map[string]int{} }
	assert from_field == {
		'a': 1
	}
}

fn test_smartcast_array_clone_in_if_and_match() {
	value := ArrayValue([1, 2])
	mut items := if value is []int { value.clone() } else { []int{} }
	items << 3
	assert items == [1, 2, 3]
	assert (value as []int) == [1, 2]
	matched := match value {
		[]int { value.clone() }
		else { []int{} }
	}
	assert matched == [1, 2]
}

type Names = []int
type NamedValue = Names | int

fn (names Names) clone() string {
	return names[0].str()
}

fn test_smartcast_collection_alias_custom_clone() {
	value := NamedValue(Names([42]))
	from_if := if value is Names { value.clone() } else { '' }
	assert from_if == '42'
	from_match := match value {
		Names { value.clone() }
		else { '' }
	}
	assert from_match == '42'
}
