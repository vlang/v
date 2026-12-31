module main

import items
import store
import words

fn test_functions_named_like_array_methods() {
	x := items.clone()
	assert x == 200
	assert items.reverse() == 'module reverse'
	assert items.first() == 201
	assert items.last()! == 202
	assert items.index(1) or { 0 } == 204
	assert items.index(0) or { 5 } == 5
	assert items.contains(2) == 'module contains 2'
	assert items.repeat(2) == 'module repeat 2'
	assert '${items.clone()} ${items.contains(1)}' == '200 module contains 1'
}

fn test_functions_named_like_string_methods() {
	assert words.to_upper() == 'module to_upper'
	assert words.to_upper() + '!' == 'module to_upper!'
	assert words.contains('w') == 'module contains w'
	assert words.repeat(2) == 'module repeat 2'
}

fn generic[T](value T) string {
	return '${value} ${items.clone()} ${words.to_upper()}'
}

fn test_generic_function() {
	assert generic(1) == '1 200 module to_upper'
	assert generic('a') == 'a 200 module to_upper'
}

fn test_the_constants_keep_their_methods() {
	assert store.total() == 9
	assert store.text() == 'OWNownown'
}
