// A program with compile-time execution checks its generic instances before it
// evaluates them. The instances of library generics must still be lowered as in a
// build without it (issues #34015 and #34016).
import arrays
import json2

type Name = string

struct Item {
	id   int
	tags []string
}

@[comptime]
fn twice(x int) int {
	return x * 2
}

const doubled = twice(21)

fn test_library_generic_interpolates_an_alias() {
	names := [Name('a'), Name('b')]
	arrays.binary_search(names, Name('z')) or {
		assert err.msg() == '.binary_search: target z not found'
	}
	assert arrays.binary_search(names, Name('b'))! == 1
	assert doubled == 42
}

fn test_library_generic_comptime_loops_and_matches() {
	n := $comptime(3 * 7)
	assert n == 21
	assert json2.encode(Item{ id: 7, tags: ['a'] }) == '{"id":7,"tags":["a"]}'
	decoded := json2.decode[json2.Any]('{"a":[1,"x",null,true]}')!
	assert decoded.str() == '{"a":[1,"x",null,true]}'
}

fn test_comptime_evaluates_a_library_generic_instance() {
	// The check renames the call to the instance before evaluation runs it.
	assert $comptime(arrays.bisect_left([1, 3], 2)) == 1
}
