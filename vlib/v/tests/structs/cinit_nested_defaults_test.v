@[has_globals]
module main

import math

enum StaticKind {
	first = 3
	second
}

fn first() int {
	return 7
}

struct StaticItem {
	label    string = 'hello'
	empty    string
	callback fn () int    = first
	root     fn (f64) f64 = math.sqrt
	kind     StaticKind   = .first
}

struct StaticGroup {
	items [2]StaticItem
}

struct StaticHolder {
	group  StaticGroup
	groups [2]StaticGroup
}

struct StaticPair {
	first  int
	second int
}

@[cinit]
__global static_defaults = StaticHolder{}

@[cinit]
__global static_text = 'literal'

@[cinit]
__global static_pair = StaticPair{
	second: 2
	first:  1
}

@[cinit]
__global static_pair_pointer = &static_pair

fn test_cinit_nested_fixed_array_defaults() {
	for group in [static_defaults.group, static_defaults.groups[0], static_defaults.groups[1]] {
		for item in group.items {
			assert item.label == 'hello'
			assert item.empty == ''
			assert item.callback() == 7
			assert item.root(9) == 3
			assert item.kind == .first
		}
	}
	assert static_text == 'literal'
	assert static_pair.first == 1
	assert static_pair.second == 2
	assert static_pair_pointer.first == 1
	assert static_pair_pointer.second == 2
}
