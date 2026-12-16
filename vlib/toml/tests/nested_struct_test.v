import json2
import toml
import toml.to

// Nested structs used to be limited to a single level, see
// https://github.com/vlang/v/issues/18110. They now decode at any depth.

struct Leaf {
	z int
}

struct Branch {
	y    int
	leaf Leaf
}

struct Tree {
	x      int
	branch Branch
}

struct Forest {
	trees  []Tree
	by_key map[string]Tree
}

const toml_text = 'x = 1

[branch]
y = 2

[branch.leaf]
z = 3
'

fn test_decode_nested_struct() {
	t := toml.decode[Tree](toml_text) or { panic(err) }
	assert t.x == 1
	assert t.branch.y == 2
	assert t.branch.leaf.z == 3
}

fn test_encode_nested_struct() {
	t := Tree{1, Branch{2, Leaf{3}}}
	assert toml.decode[Tree](toml.encode[Tree](t))! == t
}

fn test_decode_nested_struct_in_array() {
	f := toml.decode[Forest]('trees = [{ x = 1, branch = { y = 2, leaf = { z = 3 } } }]') or {
		panic(err)
	}
	assert f.trees.len == 1
	assert f.trees[0].x == 1
	assert f.trees[0].branch.y == 2
	assert f.trees[0].branch.leaf.z == 3
}

fn test_decode_nested_struct_in_map() {
	f := toml.decode[Forest]('[by_key.main]\nx = 1\n[by_key.main.branch]\ny = 2\n[by_key.main.branch.leaf]\nz = 3\n') or {
		panic(err)
	}
	assert f.by_key['main'].x == 1
	assert f.by_key['main'].branch.y == 2
	assert f.by_key['main'].branch.leaf.z == 3
}

struct Foo {
	foo int
}

struct FooBar {
	Foo
	bar int
	baz int
}

struct Inner {
	Foo
	deep string
}

struct Outer {
	Inner
	tag string
}

struct Skipped {
	Foo  @[skip]
	bar int
}

struct Remapped {
	Foo
	barbaz string @[toml: barbaz]
}

// The embedding struct's own field shadows the same-named embedded field.
struct Shadowed {
	Foo
	foo2 int @[toml: foo]
}

fn test_decode_embedded_flattened() {
	parsed := toml.decode[FooBar]('foo = 1\nbar = 2\nbaz = 3') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.bar == 2
	assert parsed.baz == 3
}

fn test_decode_embedded_table() {
	// Keys placed after a `[Foo]` header belong to that table, so the fields of the
	// embedding struct have to come before it.
	parsed := toml.decode[FooBar]('bar = 2\nbaz = 3\n\n[Foo]\nfoo = 1') or {
		panic(err)
	}
	assert parsed.foo == 1
	assert parsed.bar == 2
	assert parsed.baz == 3
}

fn test_decode_embedded_table_wins() {
	// The `[Foo]` table takes precedence over the flattened `foo` key.
	parsed := toml.decode[FooBar]('foo = 10\nbar = 2\n\n[Foo]\nfoo = 1') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.bar == 2
}

fn test_decode_embedded_nested() {
	parsed := toml.decode[Outer]('foo = 1\ndeep = "x"\ntag = "t"') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.deep == 'x'
	assert parsed.tag == 't'
}

fn test_decode_embedded_skip() {
	parsed := toml.decode[Skipped]('foo = 1\nbar = 2') or { panic(err) }
	assert parsed.foo == 0
	assert parsed.bar == 2
}

fn test_decode_embedded_attr() {
	parsed := toml.decode[Remapped]('foo = 1\nbarbaz = "def"') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.barbaz == 'def'
}

fn test_decode_embedded_keeps_defaults() {
	parsed := toml.decode[FooBar]('bar = 2') or { panic(err) }
	assert parsed.foo == 0
	assert parsed.bar == 2
	assert parsed.baz == 0
}

fn test_encode_embedded_flattened() {
	encoded := toml.encode[FooBar](FooBar{Foo{1}, 2, 3})
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo').int() == 1
	assert doc.value('bar').int() == 2
	assert doc.value('baz').int() == 3
	assert doc.value('Foo') == toml.Any(toml.Null{})
}

fn test_encode_and_decode_embedded() {
	x := FooBar{Foo{1}, 2, 3}
	assert toml.decode[FooBar](toml.encode[FooBar](x))! == x
}

fn test_encode_embedded_nested() {
	x := Outer{Inner{Foo{1}, 'x'}, 't'}
	encoded := toml.encode[Outer](x)
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo').int() == 1
	assert doc.value('deep').string() == 'x'
	assert doc.value('tag').string() == 't'
	assert doc.value('Inner') == toml.Any(toml.Null{})
	assert doc.value('Outer') == toml.Any(toml.Null{})
	assert toml.decode[Outer](encoded)! == x
}

fn test_encode_embedded_skip() {
	encoded := toml.encode[Skipped](Skipped{Foo{1}, 2})
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo') == toml.Any(toml.Null{})
	assert doc.value('bar').int() == 2
}

fn test_encode_embedded_shadowed() {
	encoded := toml.encode[Shadowed](Shadowed{Foo{1}, 42})
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo').int() == 42
}

// `toml.Date`, `toml.Time` and `toml.DateTime` are TOML scalars, so an embedded one
// is kept as a single value under its type name instead of being flattened.
struct DateStamp {
	toml.Date
}

struct TimeStamp {
	toml.Time
	name string
}

struct DateTimeStamp {
	toml.DateTime
}

fn test_encode_and_decode_embedded_date() {
	original := DateStamp{toml.Date{'2026-09-30'}}
	encoded := toml.encode[DateStamp](original)
	assert encoded == 'Date = 2026-09-30'
	restored := toml.decode[DateStamp](encoded)!
	assert restored.date == original.date
}

fn test_encode_and_decode_embedded_time() {
	original := TimeStamp{toml.Time{'07:32:59'}, 'x'}
	encoded := toml.encode[TimeStamp](original)
	assert encoded == 'Time = 07:32:59\nname = "x"'
	restored := toml.decode[TimeStamp](encoded)!
	assert restored.time == original.time
	assert restored.name == original.name
}

fn test_encode_and_decode_embedded_datetime() {
	original := DateTimeStamp{toml.DateTime{'1979-05-27T07:32:00Z'}}
	encoded := toml.encode[DateTimeStamp](original)
	assert encoded == 'DateTime = 1979-05-27T07:32:00Z'
	restored := toml.decode[DateTimeStamp](encoded)!
	assert restored.datetime == original.datetime
}

fn test_decode_embedded_date_keeps_default() {
	parsed := toml.decode[DateStamp]('other = 1') or { panic(err) }
	assert parsed.date == ''
}

// The parser descends recursively into inline tables and arrays, so the
// stack bounds how deeply they can nest. The iarna suite has
// `values/qa-table-inline-nested-1000.toml` and
// `values/qa-array-inline-nested-1000.toml` (1001 levels each), which the
// toml CI job parses on the 8 MB main thread of Linux. Each document is
// parsed in a spawned thread here, because threads get an 8 MB stack on
// every 64-bit target, while the main thread of Windows has only 1 MB.
const levels = 1001

fn nested_tables(n int) string {
	return 'key = ' + '{key = '.repeat(n - 1) + '{}' + '}'.repeat(n - 1) + '\n'
}

fn nested_arrays(n int) string {
	return 'key = ' + '['.repeat(n) + ']'.repeat(n) + '\n'
}

fn nested_tables_with_dotted_key(n int) string {
	return 'key = ' + '{key = '.repeat(n - 1) + '{a.b = 1}' + '}'.repeat(n - 1) + '\n'
}

fn nested_arrays_of_tables(n int) string {
	return 'key = ' + '[{key = '.repeat(n) + '1' + '}]'.repeat(n) + '\n'
}

// parse_and_query parses `source` and returns the TOML text of the value at
// `key`, or `ok` when `key` is empty. Querying is recursive too, so it runs in
// the same thread as the parser.
fn parse_and_query(source string, key string) string {
	doc := toml.parse_text(source) or { return 'parse error: ${err}' }
	if key == '' {
		return 'ok'
	}
	return doc.value(key).to_toml()
}

fn parse_in_thread(source string, key string) string {
	t := spawn parse_and_query(source, key)
	return t.wait()
}

fn test_inline_tables_nested_1001_levels() {
	key := 'key.'.repeat(levels - 1) + 'key'
	assert parse_in_thread(nested_tables(levels), key) == '{ }'
}

fn test_arrays_nested_1001_levels() {
	assert parse_in_thread(nested_arrays(levels), '') == 'ok'
}

fn test_dotted_key_in_inline_tables_nested_1001_levels() {
	key := 'key.'.repeat(levels) + 'a.b'
	assert parse_in_thread(nested_tables_with_dotted_key(levels), key) == '1'
}

fn test_arrays_of_inline_tables_nested_500_levels() {
	key := 'key[0].'.repeat(500) + 'key'
	assert parse_in_thread(nested_arrays_of_tables(500), key) == '1'
}

// The nesting depth limit (max_nesting_depth in vlib/toml/parser/parser.v)
// turns unbounded parser recursion into a bounded parse error, instead of a
// stack-overflow process abort at deeper input (issue #31946). Keep this
// constant in sync with the parser.
const max_nesting_depth = 1024

fn at_limit_nested_arrays() string {
	return 'key = ' + '['.repeat(max_nesting_depth) + ']'.repeat(max_nesting_depth)
}

fn at_limit_nested_inline_tables() string {
	return 'key = ' + '{key = '.repeat(max_nesting_depth) + '0' + '}'.repeat(max_nesting_depth)
}

fn test_nesting_at_max_nesting_depth_still_parses() {
	// deep parse checks run in spawned threads: threads have an 8 MB stack
	// on every 64-bit target, while the main thread of Windows has 1 MB.
	assert parse_in_thread(at_limit_nested_arrays(), '') == 'ok'
	assert parse_in_thread(at_limit_nested_inline_tables(), '') == 'ok'
}

fn test_nesting_over_max_nesting_depth_errors_instead_of_crashing() {
	arr_bad := 'key = ' + '['.repeat(max_nesting_depth + 1) + ']'.repeat(max_nesting_depth + 1)
	if doc := toml.parse_text(arr_bad) {
		// a successful parse here would mean the nesting guard regressed
		// into a potential stack-overflow abort again
		_ = doc
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}

	tbl_bad := 'key = ' + '{key = '.repeat(max_nesting_depth + 1) + '0' + '}'.repeat(max_nesting_depth + 1)
	if doc := toml.parse_text(tbl_bad) {
		_ = doc
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// mixed_nesting alternates array and inline-table containers along one
// chain, so the shared counter counts both forms in a single document.
fn mixed_nesting(n int) string {
	mut opens := []string{}
	for i in 0 .. n {
		opens << if i % 2 == 0 { '[' } else { '{key = ' }
	}
	mut closing := []string{}
	for i := n - 1; i >= 0; i-- {
		closing << if opens[i].len == 1 { ']' } else { '}' }
	}
	return 'key = ' + opens.join('') + '0' + closing.join('')
}

fn test_mixed_array_and_inline_table_nesting_at_both_boundaries() {
	assert parse_in_thread(mixed_nesting(max_nesting_depth), '') == 'ok'

	assert parse_in_thread(mixed_nesting(max_nesting_depth + 1), '').contains('maximum nesting depth')
}

// sibling containers each start from zero depth: without the deferred
// decrements, the second sibling would inherit the first one's depth.
fn test_sibling_containers_do_not_accumulate_depth() {
	sub := '['.repeat(max_nesting_depth - 1) + '0' + ']'.repeat(max_nesting_depth - 1)
	doc := 'key = [' + sub + ',' + sub + ',' + sub + ']'
	assert parse_in_thread(doc, '') == 'ok'
}

fn test_path_keys_survive_parser_disposal() {
	document := toml.parse_text('root."nested.key".value = 7\n'.clone())!
	gc_collect()
	expected := '{"root":{"nested.key":{"value":7}}}'
	actual := json2.encode(to.json_any(document.to_any()))
	assert actual == expected
}

fn test_nested_array_paths_preserve_table_values() {
	inputs := [
		'[[a]]\n[[a.b]]\nx=1\n[[a]]\n[a.b]\nx=2\n',
		'a=[{c={d=1}},{c={d=2}}]\n[[c.e]]\nvalue=3\n',
		'[[a]]\nc={d=1}\n[[c.e]]\nvalue=2\n',
		'[[a]]\nc={d=1}\n[[a]]\n[a.c]\ne=2\n',
		'[[a.b]]\nc={d=1}\n[[c.e]]\nvalue=2\n',
		'[[a.b]]\nc={d=1}\n[[a.b]]\n[a.b.c]\ne=2\n',
		'[[a]]\nc={d={e=1}}\n[[a]]\n[[a.c.d]]\ne=2\n',
		'[[a.b.c]]\nx=1\n[[a.b.c]]\nx=2\n',
		'[[a]]\nid=1\n[[a.b.c]]\nx=1\n[[a]]\nid=2\n[[a.b.c]]\nx=2\n',
		'[["a.b".c.d]]\nx=1\n',
		'[[a.b]]\ntrue=1\nfalse=2\n',
		'[[a.b.c]]\nx=1\n[a.b.c.meta]\ny=2\n[[a.b.c]]\nx=3\n',
		'[[a.b]]\nid=1\n[[a.b.c]]\nx=1\n[[a.b]]\nid=2\n[[a.b.c]]\nx=2\n',
	]
	expected := [
		'{"a":[{"b":[{"x":1}]},{"b":{"x":2}}]}',
		'{"a":[{"c":{"d":1}},{"c":{"d":2}}],"c":{"e":[{"value":3}]}}',
		'{"a":[{"c":{"d":1}}],"c":{"e":[{"value":2}]}}',
		'{"a":[{"c":{"d":1}},{"c":{"e":2}}]}',
		'{"a":{"b":[{"c":{"d":1}}]},"c":{"e":[{"value":2}]}}',
		'{"a":{"b":[{"c":{"d":1}},{"c":{"e":2}}]}}',
		'{"a":[{"c":{"d":{"e":1}}},{"c":{"d":[{"e":2}]}}]}',
		'{"a":{"b":{"c":[{"x":1},{"x":2}]}}}',
		'{"a":[{"id":1,"b":{"c":[{"x":1}]}},' +
			'{"id":2,"b":{"c":[{"x":2}]}}]}',
		'{"a.b":{"c":{"d":[{"x":1}]}}}',
		'{"a":{"b":[{"true":1,"false":2}]}}',
		'{"a":{"b":{"c":[{"x":1,"meta":{"y":2}},{"x":3}]}}}',
		'{"a":{"b":[{"id":1,"c":[{"x":1}]},' +
			'{"id":2,"c":[{"x":2}]}]}}',
	]
	for i, input in inputs {
		document := toml.parse_text(input)!
		actual := json2.decode[json2.Any](to.json(document))!
		want := json2.decode[json2.Any](expected[i])!
		assert actual == want, input
	}
}

fn test_nested_array_headers_reject_immutable_parents() {
	inputs := [
		'[[a]]\nc={d=1}\n[[a.c.e]]\nvalue=2\n',
		'[[a.b]]\nc={d=1}\n[[a.b.c.e]]\nvalue=2\n',
		'[[a.b]]\nc={d=1}\n[a.b.c]\ne=2\n',
		'a = {b={}}\n[[a.b.c]]\nx=1\n',
		'a.b = {c=[]}\n[[a.b.c]]\nx=1\n',
		'a = [{x=1}]\n[[a.b]]\ny=2\n',
		'a.b = [{x=1}]\n[a.b.c]\ny=2\n',
	]
	for input in inputs {
		if _ := toml.parse_text(input) {
			assert false, input
		}
	}
}

fn test_array_table_depth_is_not_limited_to_two_components() {
	parts := []string{len: 24, init: 'level${index}'}
	path := parts.join('.')
	document := toml.parse_text('[[${path}]]\nvalue=7\n')!
	entries := document.value(path).array()
	assert entries.len == 1
	value := entries[0].as_map()['value'] or { panic('missing value') }
	assert value.int() == 7
}
