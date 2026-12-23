module main

import nostr
import toml
import withstr
import x.json2

// A `str` method declared for `withstr.Any`, `[]withstr.Any` or
// `map[string]withstr.Any` must not be used to stringify the same-named types
// from `nostr` (`json2.Any` vs `toml.Any`).
fn test_sum_type_str_does_not_use_same_named_type_methods() {
	arr := nostr.Any([nostr.Any(1), nostr.Any('s')])
	for s in [arr.string(), arr.str(), '${arr}'] {
		assert !s.contains('withstr'), s
		assert s.starts_with('Any(['), s
	}
	m := nostr.Any({
		'k': nostr.Any(2)
	})
	for s in [m.string(), m.str(), '${m}'] {
		assert !s.contains('withstr'), s
		assert s.starts_with('Any({'), s
	}
	assert nostr.Any(3).string() == 'Any(3)'
	assert nostr.Any('x').string() == 'x'
	assert withstr.Any(1).str() == 'withstr-any'
}

fn test_array_and_map_str_do_not_use_same_named_type_methods() {
	arr := [nostr.Any(1), nostr.Any('s')]
	for s in [arr.str(), arr.text(), '${arr}'] {
		assert !s.contains('withstr'), s
		assert s.contains('Any(1)'), s
		assert s.contains("Any('s')"), s
	}
	m := {
		'k': nostr.Any(2)
	}
	for s in [m.str(), '${m}'] {
		assert !s.contains('withstr'), s
		assert s.contains('Any(2)'), s
	}
	assert [withstr.Any(1)].str() == 'withstr-array'
	assert {
		'k': withstr.Any(1)
	}.str() == 'withstr-map'
}

fn test_struct_and_enum_str_do_not_use_same_named_type_methods() {
	p := nostr.Point{
		x: 7
	}
	for s in [p.str(), p.text(), '${p}'] {
		assert !s.contains('withstr'), s
		assert s.contains('x: 7'), s
	}
	c := nostr.Color.red
	for s in [c.str(), c.text(), '${c}'] {
		assert s == 'red', s
	}
	assert withstr.Point{}.str() == 'withstr-point'
	assert withstr.Color.red.str() == 'withstr-color'
}

struct TomlJson2Config {
	key string
}

// `toml.Any` has no `str` for its `[]Any` variant while `json2.Any` does; using
// both modules in one program must not route `toml.Any` through `json2.[]Any.str`.
fn test_toml_decode_and_json2_encode_in_one_program() {
	t := toml.decode[TomlJson2Config]('key = "val"')!
	assert t.key == 'val'
	assert t.str().contains("key: 'val'")
	assert json2.encode[TomlJson2Config](t) == '{"key":"val"}'
}

// The program's alias is named like the `Parser` struct of `toml.parser`, which toml's own
// `parser.new_parser()` returns; that call used to get the program's alias as its type.
type Parser = fn (string) int

fn test_program_alias_named_like_a_module_type() {
	doc := toml.parse_text('name = "John"') or { panic(err) }
	assert doc.value('name').string() == 'John'
	count := Parser(fn (s string) int {
		return s.len
	})
	assert count('abc') == 3
}

// toml has a sum type `Any` and calls `a.str()` on it in its own code; this
// program's interface `Any` does not change what `Any` means there.
interface Any {}

fn test_module_code_keeps_its_own_sum_type_named_like_a_program_interface() {
	doc := toml.parse_text('a = 1')!
	assert doc.value('a').string().contains('1')
	assert doc.value('a').int() == 1
	held := Any(1)
	assert held is int
}
