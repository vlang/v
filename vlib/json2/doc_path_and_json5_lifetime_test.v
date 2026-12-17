// JSON5 document and path coverage follows the API now provided by json2.
module json2

import os

struct DocCoverageSample {
	name  string
	count int
}

const sample_doc = '{a: {b: [10, 20, 30]}}'
const quoted_path = 'a."b.c"'
const quoted_doc = '{a: {"b.c": 5}}'

fn load_sample() !Doc {
	return parse_text(sample_doc, json5: true)!
}

fn test_doc_value_walks_keys_indices_and_quoted_keys() {
	d := load_sample()!
	assert d.value('a.b[0]').int() == 10
	assert d.value('a.b[2]').int() == 30
	assert d.value('a').as_array().len == 1
	// Measured: an out-of-range index and a missing key both resolve to
	// `null` rather than erroring.
	assert d.value('a.b[9]') is Null
	assert d.value('a.zz') is Null
	// A quoted key keeps the dot it contains.
	assert parse_text(quoted_doc, json5: true)!.value(quoted_path).int() == 5
}

fn test_doc_value_is_null_when_a_step_meets_the_wrong_shape() {
	d := parse_text('{a: [], b: {}}', json5: true)!
	assert d.value('a[0]') is Null
	assert d.value('b.zz') is Null
	// Walking a key into an array, and an index into an object, are both null.
	assert d.value('a.zz') is Null
	assert d.value('[0]') is Null
}

fn test_doc_value_opt_returns_the_value_when_the_path_resolves() {
	d := load_sample()!
	assert d.value_opt('a.b[1]')!.int() == 20
	// `a` is the inner object, so coercing it to an array yields one element,
	// which is that object's only member.
	assert d.value_opt('a')!.as_array().len == 1
	assert 'b' in d.value_opt('a')!.as_map()
}

fn test_doc_value_opt_reports_a_missing_key_as_a_name_error() {
	d := load_sample()!
	if value := d.value_opt('a.zz') {
		assert false, 'a missing key must error, got `${value.str()}`'
	} else {
		assert err.msg() == 'json2: no key `a.zz`'
	}
}

fn test_doc_get_separates_a_bad_path_from_a_missing_key() {
	d := load_sample()!
	// Missing and malformed paths are none; a present JSON null remains a value.
	if v := d.get('a[x]') {
		assert false, 'a malformed path must be none, got `${v.str()}`'
	}
	assert d.get('a.zz') == none
	null_doc := parse_text('{"a": null}')!
	if v := null_doc.get('a') {
		assert v is Null
	} else {
		assert false, 'a present null must resolve'
	}
	if v := d.get('a.b[0]') {
		assert v.int() == 10
	} else {
		assert false, 'a present key must resolve'
	}
}

fn test_doc_decode_reads_the_whole_document() {
	d := parse_text('{name: "bob", count: 3}', json5: true)!
	s := d.decode[DocCoverageSample]()!
	assert s.name == 'bob'
	assert s.count == 3
}

// ---------------------------------------------------------------------
// parse_path / resolve_path
// ---------------------------------------------------------------------

fn test_path_step_str_round_trips_each_form() {
	steps := parse_path('a.b[2].c')!
	assert steps.len == 4
	assert steps[0].str() == 'a'
	assert steps[1].str() == 'b'
	assert steps[2].str() == '[2]'
	assert steps[3].str() == 'c'
	// Measured: an index step carries an empty key and the parsed index,
	// which is what `is_index` reports.
	assert steps[2].key == ''
	assert steps[2].index == 2
	assert !steps[0].is_index()
	assert steps[2].is_index()
}

fn test_path_step_is_index_is_true_only_for_index_steps() {
	steps := parse_path('[0][7]')!
	assert steps.len == 2
	assert steps[0].is_index()
	assert steps[1].is_index()
	assert steps[0].index == 0
	assert steps[1].index == 7
	key_step := PathStep{
		key:   'a'
		index: -1
	}
	assert !key_step.is_index()
	// A key step is sentinel-marked with index -1, so `is_index` is a
	// comparison against that value rather than a separate flag.
	zero_key := PathStep{
		key:   'a'
		index: 0
	}
	assert zero_key.is_index()
}

fn test_parse_path_keeps_a_dot_inside_a_quoted_key() {
	steps := parse_path(quoted_path)!
	assert steps.len == 2
	assert steps[0].key == 'a'
	assert steps[1].key == 'b.c'
	assert steps[1].index == -1
	// Single quotes work the same way.
	assert parse_path("'a b'")![0].key == 'a b'
}

fn test_parse_path_of_an_empty_string_has_no_steps() {
	assert parse_path('')!.len == 0
	assert parse_path('')!.str() == '[]'
}

fn test_parse_path_rejects_a_bracket_that_is_not_an_index() {
	// Each of these is a path the walker cannot read; every one errors rather
	// than silently producing a wrong step.
	assert path_fails('a[x]')
	assert path_fails('a[]')
	assert path_fails('a[')
}

fn test_parse_path_rejects_an_unterminated_quote() {
	assert path_fails('a."b')
	assert path_fails("a.'b")
}

fn test_parse_path_rejects_text_after_a_quoted_key() {
	assert path_fails('a."b"c')
	assert path_fails("a.'b'c")
}

fn test_parse_path_rejects_a_quote_inside_a_bare_key() {
	assert path_fails('a"b')
}

fn test_resolve_path_matches_the_shape_of_each_step() {
	nested := parse(sample_doc, json5: true)!
	step := parse_path('a.b[1]')!
	assert resolve_path(nested, step).int() == 20
	// A missing key, an out-of-range index, a key walked into an array and an
	// index walked into an object are all `null`.
	assert resolve_path(nested, parse_path('a.zz')!) is Null
	assert resolve_path(nested, parse_path('a.b[9]')!) is Null
	assert resolve_path(nested, parse_path('a.b.zz')!) is Null
	assert resolve_path(nested, parse_path('[0]')!) is Null
	assert resolve_path(nested, parse_path('a.b')!).as_array().len == 3
	assert resolve_path(nested, parse_path('a.b')!).as_array()[2].int() == 30
}

fn test_resolve_path_of_no_steps_returns_the_document_itself() {
	nested := parse(sample_doc, json5: true)!
	whole := resolve_path(nested, [])
	assert whole is map[string]Any
	assert 'a' in whole.as_map()
	// And a path with no steps applied to an array is the array itself.
	assert resolve_path(parse('[1]')!, []).as_array().len == 1
}

fn test_parse_file_reads_a_json5_document_from_disk() {
	path := os.join_path(os.vtmp_dir(), 'json5_doc_path_coverage_${os.getpid()}.json5')
	os.write_file(path, '{name: "file", count: 12}\n')!
	defer { os.rm(path) or {} }
	d := parse_file(path, json5: true)!
	assert d.value('name').str() == 'file'
	assert d.value('count').int() == 12
}

fn test_decode_any_converts_an_already_parsed_tree() {
	value := parse('{name: "bob", count: 3}', json5: true)!
	s := decode_any[DocCoverageSample](value, json5: true)!
	assert s.name == 'bob'
	assert s.count == 3
}

fn path_fails(path string) bool {
	if steps := parse_path(path) {
		assert false, '`${path}` must not parse, got ${steps.len} steps'
	}
	return true
}

fn test_doc_accessors_preserve_document_under_ownership() {
	root := os.join_path(os.vtmp_dir(), 'json2_doc_ownership_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import json2

fn main() {
	doc := json2.new_doc(json2.Any(map[string]json2.Any{"a": json2.Any("one")}), json2.DecoderOptions{})
	first := doc.value("a")
	second := doc.value("a")
	assert first.str() == "one"
	assert second.str() == "one"
	assert doc.value_opt("a")!.str() == "one"
	assert (doc.get("a") or { panic("missing a") }).str() == "one"
	assert doc.get("missing") == none
	root := doc.to_any()
	assert root.str() == \'{"a":"one"}\'
	assert doc.str() == \'{"a":"one"}\'
}
')!
	out := os.exec([@VEXE, '-gc', 'none', '-ownership', 'run', source])
	assert out.exit_code == 0, out.output
}

struct Json5BorrowedStrings {
	name        string
	items       []string
	object_text string
	raw         string @[raw]
}

struct Json5RetainedStringHook {
mut:
	text string
}

fn (mut value Json5RetainedStringHook) from_json_string(text string) ! {
	value.text = text
}

struct Json5RetainedNumberHook {
mut:
	text string
}

fn (mut value Json5RetainedNumberHook) from_json_number(text string) ! {
	value.text = text
}

fn test_json5_returned_strings_survive_allocations_and_buffer_reuse() {
	mut buffer := DecodeBuffer{}
	root := decode_json5[string]("'root string'")!
	fields := decode_reuse[Json5BorrowedStrings]("{name:'field string',items:['array string'],object_text:{key:'object string'},raw:{key:'raw string'}}",
		mut buffer,
		json5: true
	)!
	values := decode_json5[map[string]string]("{'map key':'map value'}")!
	dynamic := decode_json5[Any]("{bareKey:'dynamic string'}")!
	dynamic_root := decode_json5[Any]("'dynamic root string'")!
	escaped := decode_json5[string]("'escaped\\nstring'")!
	string_hook := decode_json5[Json5RetainedStringHook]("'hook string'")!
	number_hook := decode_json5[Json5RetainedNumberHook]('0x1234')!
	mut allocations := [][]u8{}
	for i in 0 .. 256 {
		// Occupy freed parser allocations of different sizes and repeatedly reuse tokens.
		allocations << []u8{len: 16 + i, init: u8(i)}
		next := decode_reuse[Json5BorrowedStrings]("{name:'replacement',items:['other'],object_text:{key:'other'},raw:{key:'other'}}",
			mut buffer,
			json5: true
		)!
		assert next.name == 'replacement'
	}
	assert allocations.len == 256
	assert root == 'root string'
	assert fields.name == 'field string'
	assert fields.items == ['array string']
	assert fields.object_text == '{"key":"object string"}'
	assert fields.raw == '{"key":"raw string"}'
	assert values.keys() == ['map key']
	assert values['map key'] == 'map value'
	assert dynamic.as_map().keys() == ['bareKey']
	assert (dynamic.as_map()['bareKey'] or { panic('missing key') }).str() == 'dynamic string'
	assert dynamic_root.str() == 'dynamic root string'
	assert escaped == 'escaped\nstring'
	assert string_hook.text == 'hook string'
	assert number_hook.text == '0x1234'
}

@[manualfree]
fn test_file_decoding_returns_owned_strings_in_both_dialects() {
	for json5 in [false, true] {
		path := os.join_path(os.temp_dir(), 'json2_file_lifetime_${os.getpid()}_${json5}.json')
		defer { os.rm(path) or {} }
		os.write_file(path, '"root string"')!
		root := decode_file[string](path, json5: json5)!
		dynamic_root := parse_file(path, json5: json5)!
		string_hook := decode_file[Json5RetainedStringHook](path, json5: json5)!
		os.write_file(path, '{"name":"field string","items":["array string"],"object_text":{"key":"object string"},"raw":{"key":"raw string"}}')!
		fields := decode_file[Json5BorrowedStrings](path, json5: json5)!
		dynamic := parse_file(path, json5: json5)!
		os.write_file(path, '{"map key":"map value"}')!
		values := decode_file[map[string]string](path, json5: json5)!
		os.write_file(path, '4660')!
		number_hook := decode_file[Json5RetainedNumberHook](path, json5: json5)!
		mut allocations := [][]u8{}
		for i in 0 .. 256 {
			allocations << []u8{len: 16 + i, init: u8(i)}
		}
		assert allocations.len == 256
		assert root == 'root string'
		assert dynamic_root.root.str() == 'root string'
		assert string_hook.text == 'root string'
		assert fields.name == 'field string'
		assert fields.items == ['array string']
		assert fields.object_text == '{"key":"object string"}'
		assert fields.raw == '{"key":"raw string"}'
		assert (dynamic.root.as_map()['name'] or { panic('missing name') }).str() == 'field string'
		assert values.keys() == ['map key']
		assert values['map key'] == 'map value'
		assert number_hook.text == '4660'
	}
}

@[manualfree]
fn test_file_decoding_returns_owned_scalar_strings_in_both_dialects() {
	for json5 in [false, true] {
		path := os.join_path(os.temp_dir(), 'json2_file_scalar_lifetime_${os.getpid()}_${json5}.json')
		defer { os.rm(path) or {} }
		os.write_file(path, '"root string"')!
		root := decode_file[string](path, json5: json5)!
		doc := parse_file(path, json5: json5)!
		os.write_file(path, '"replacement"')!
		for _ in 0 .. 256 {
			other := decode_file[string](path, json5: json5)!
			assert other == 'replacement'
			unsafe { other.free() }
		}
		assert root == 'root string'
		assert doc.root.str() == 'root string'
	}
}
