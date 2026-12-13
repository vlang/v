// A `@[comptime]` function makes the build check the instances of its generics
// before compile-time execution. The library instances of that check must still
// reach C lowered: their `$for` and `match` used to be emitted as parsed.
import arrays
import json2

@[comptime]
fn build_number() int {
	return 40 + 2
}

const build = build_number()

struct Item {
	name  string
	count int
}

struct Row {
	id int
}

fn test_library_generics_in_a_build_with_compile_time_execution() {
	assert build == 42
	raw := json2.decode[json2.Any]('{"a":1}')!
	assert raw.str() == '{"a":1}'
	item := json2.decode[Item]('{"name":"x","count":3}')!
	assert item == Item{'x', 3}
	// The check names these instances by their C names in `main`, after it drops them.
	items := arrays.map_indexed[Row, Item]([Row{5}, Row{7}], fn (i int, r Row) Item {
		return Item{'r', r.id + i}
	})
	assert items == [Item{'r', 5}, Item{'r', 8}]
	groups := arrays.group_by[string, Item](items, fn (it Item) string {
		return it.name
	})
	assert groups['r'].len == 2
	// Function values that no direct call asks for: the check renamed them too.
	sum := arrays.sum[int]
	assert sum([1, 2])! == 3
	decode_row := json2.decode[Row]
	assert decode_row('{"id":4}')! == Row{4}
}

fn test_comptime_evaluates_a_library_generic_instance() {
	// The check renames the call to the instance before evaluation runs it.
	assert $comptime(arrays.bisect_left([1, 3], 2)) == 1
}
