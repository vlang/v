// The value of an `if` or a `match` whose branch is `x.clone()`, with `x` narrowed to an array or a
// map there, has the type of the variant, not the one of the sum type (or the interface).
type Value = []int | int | map[string]int

type Row = []int
type Other = []string | Row | int

type OwnRow = []int
type Own = Orig | OwnRow | int

struct Copy {
	n int
}

struct Orig {
	n int
}

struct Box {
	value Value
}

interface Anything {}

fn (o Orig) clone() Copy {
	return Copy{o.n + 1}
}

fn (r OwnRow) clone() Own {
	return Own(r.len)
}

fn matcher(value Value) fn (string) bool {
	options := if value is map[string]int { value.clone() } else { map[string]int{} }
	return fn [options] (key string) bool {
		return key in options
	}
}

fn list_len(value Value, n int) int {
	list := if value is []int {
		value.clone()
	} else if n > 2 {
		[]int{}
	} else {
		[n]
	}
	return list.len
}

fn test_map_variant() {
	value := Value({
		'a': 1
	})
	mut options := if value is map[string]int { value.clone() } else { map[string]int{} }
	options['b'] = 2
	assert options == {
		'a': 1
		'b': 2
	}
	assert value == Value({
		'a': 1
	})
	assert matcher(value)('a')
	assert !matcher(value)('b')
	assert !matcher(Value(1))('a')
	of_match := match value {
		map[string]int { value.clone() }
		else { map[string]int{} }
	}

	assert of_match.len == 1
	box := Box{value}
	of_field := if box.value is map[string]int { box.value.clone() } else { map[string]int{} }
	assert 'a' in of_field
	pointer := &value
	of_pointer := if pointer is map[string]int { pointer.clone() } else { map[string]int{} }
	assert of_pointer.len == 1
}

fn test_array_variant() {
	assert list_len(Value([1, 2]), 0) == 2
	assert list_len(Value(1), 3) == 0
	assert list_len(Value(1), 0) == 1
}

fn test_alias_variant() {
	value := Other(Row([1, 2]))
	row := if value is Row { value.clone() } else { Row([]int{}) }
	assert row.len == 2
}

fn test_interface() {
	value := Anything([1, 2])
	list := if value is []int { value.clone() } else { []int{} }
	assert list == [1, 2]
}

fn clone_if_array(value Anything) Anything {
	result := if value is []int { value.clone() } else { value }
	return result
}

fn test_branches_with_the_variant_and_its_interface() {
	assert clone_if_array(1) as int == 1
	assert clone_if_array([1, 2]) as []int == [1, 2]
}

fn test_declared_clone_keeps_its_return_type() {
	orig := Own(Orig{1})
	copy := if orig is Orig { orig.clone() } else { Copy{} }
	assert copy.n == 2
	row := Own(OwnRow([1, 2]))
	own := if row is OwnRow { row.clone() } else { Own(0) }
	assert own == Own(2)
}

fn test_branches_with_the_variant_and_its_sum_type() {
	for value in [Value([1, 2]), Value(3)] {
		cloned := if value is []int { value.clone() } else { value }
		assert cloned == value
		narrowed := if value is []int { value } else { value }
		assert narrowed == value
		reversed := if value !is []int { value } else { value.clone() }
		assert reversed == value
		chained := if value is int {
			value
		} else if value is []int {
			value.clone()
		} else {
			value
		}
		assert chained == value
	}
}
