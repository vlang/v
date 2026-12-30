module main

import items
import second.part
import settings as conf
import store

struct Mine {
	store.Limits
	options store.Options
}

// Issue #38920: a default reads the constants of its own module, whatever the file that
// creates the struct imports.
fn test_default_reads_constant_named_like_import() {
	b := store.Box{}
	assert b.count == 3
	assert b.size == 7
	assert b.double == 14
	assert b.copy == [1, 2, 3]
	assert b.text == '3 7'
	assert b.fixed == [3, 7]!
	assert b.max == 10
	assert b.limits.max == 3
	assert items.len == 100
	assert conf.level == 500
	assert conf.double() == 700
}

fn test_default_reads_constant_named_like_local() {
	names := ['x']
	top := 1
	assert store.Box{}.named == 11
	assert names.len == top
}

fn test_default_of_params_embedded_and_nested_struct() {
	assert store.describe() == '3 7'
	assert store.describe(size: 1) == '3 1'
	mine := Mine{}
	assert mine.max == 10
	assert mine.options.count == 3
	boxes := []store.Box{len: 1}
	assert boxes[0].count == 3
}

fn test_default_used_in_another_file_of_its_module() {
	assert store.read() == '5 500'
}

fn test_default_reads_import_of_its_own_file() {
	b := store.Imported{}
	assert b.size == 1
	assert int(b.kind) == 1
	assert b.name == 'first'
	assert part.size == 2
	assert int(part.Kind.large) == 2
	assert part.name() == 'second'
}
