module main

// Case pairs the two name spellings the generator derives from one proto name.
// The fields are not named `pascal`/`snake` on purpose: see the note in namer.v
// about `pascal` reaching the generated C verbatim.
struct Case {
	input string
	upper string
	snake string
}

const case_table = [
	Case{'get_request', 'GetRequest', 'get_request'}
	Case{'GetRequest', 'GetRequest', 'get_request'}
	Case{'get_request_', 'GetRequest', 'get_request_'}
	Case{'__foo', 'Foo', 'foo'}
	Case{'foo__bar', 'FooBar', 'foo_bar'}
	Case{'FOO', 'FOO', 'foo'}
	Case{'a', 'A', 'a'}
	Case{'one', 'One', 'one'}
	Case{'foo_bar_baz_', 'FooBarBaz', 'foo_bar_baz_'}
	Case{'', '', ''}
	Case{'_', '', ''}
	Case{'OneTwoThree', 'OneTwoThree', 'one_two_three'}
	Case{'HTTPServer', 'HTTPServer', 'httpserver'}
	Case{'aB', 'AB', 'a_b'}
	Case{'AB', 'AB', 'ab'}
	Case{'get2Value', 'Get2Value', 'get2value'}
	Case{'XMLHttpRequest', 'XMLHttpRequest', 'xmlhttp_request'}
]

fn test_pascal_case() {
	for c in case_table {
		assert pascal_case(c.input) == c.upper, 'pascal_case(${c.input})'
	}
}

fn test_snake_case() {
	for c in case_table {
		assert snake_case(c.input) == c.snake, 'snake_case(${c.input})'
	}
}

fn test_ascii_case_helpers() {
	assert to_upper(`a`) == `A`
	assert to_upper(`A`) == `A`
	assert to_upper(`0`) == `0`
	assert to_lower(`A`) == `a`
	assert to_lower(`a`) == `a`
	assert to_lower(`9`) == `9`
	assert is_upper_ascii(`A`)
	assert !is_upper_ascii(`a`)
	assert !is_upper_ascii(`1`)
	assert is_lower_ascii(`a`)
	assert !is_lower_ascii(`A`)
	assert !is_lower_ascii(`_`)
}

fn test_is_v_keyword() {
	// Only the exact reserved words are keywords: a suffixed or capitalised form
	// is not, which is what lets safe_field_name/safe_type_name escape by suffix.
	assert is_v_keyword('fn')
	assert is_v_keyword('mut')
	assert is_v_keyword('type')
	assert is_v_keyword('__global')
	assert !is_v_keyword('Type')
	assert !is_v_keyword('type_')
	assert !is_v_keyword('')
	assert !is_v_keyword('request')
}

fn test_safe_field_name() {
	assert safe_field_name('type') == 'type_'
	assert safe_field_name('mut') == 'mut_'
	assert safe_field_name('id') == 'id'
	// A field name keeps the schema's own casing; only keywords are suffixed.
	assert safe_field_name('userName') == 'userName'
	assert safe_field_name('Type') == 'Type'
}

fn test_safe_type_name() {
	assert safe_type_name('type') == 'Type'
	assert safe_type_name('get_request') == 'GetRequest'
	// The keyword check runs on the PascalCase form, so a lowercase keyword is
	// capitalised rather than escaped.
	assert safe_type_name('GetRequest') == 'GetRequest'
}

fn test_single_capital_name() {
	assert single_capital_name('M')
	assert !single_capital_name('m')
	assert !single_capital_name('MM')
	assert !single_capital_name('')
}

fn test_codec_function_names() {
	assert method_name('GetRequest') == 'get_request'
	assert decode_fn_name('GetRequest') == 'decode_get_request'
	assert decode_with_fn_name('GetRequest') == 'decode_get_request_with'
	assert read_fn_name('GetRequest') == 'read_get_request'
	assert map_encode_fn_name('KV', 'entries') == 'encode_kv_map_entries'
	assert map_entry_read_fn_name('KV', 'entries') == 'read_kv_map_entries_entry'
}

fn test_zero_value() {
	assert zero_value('int') == 'int(0)'
	assert zero_value('i32') == 'i32(0)'
	assert zero_value('u64') == 'u64(0)'
	assert zero_value('uint') == 'uint(0)'
	assert zero_value('rune') == 'rune(0)'
	assert zero_value('f32') == 'f32(0)'
	assert zero_value('f64') == 'f64(0)'
	assert zero_value('bool') == 'false'
	assert zero_value('string') == "''"
	// A composite type keeps its literal form.
	assert zero_value('Sub') == 'Sub{}'
	assert zero_value('map[string]int') == 'map[string]int{}'
}

fn test_join_package() {
	assert join_package(['google', 'rpc'], 'Status') == 'GoogleRpcStatus'
	assert join_package(['google'], 'Inner') == 'GoogleInner'
	// No package part means the type name alone is the flattened name.
	assert join_package([], 'Status') == 'Status'
}

// Option parsing for the tool's command line: what each flag sets, and which
// inputs are rejected before a .proto file is ever read.

struct OptionCase {
	name string
	raw  []string
	want PbgenOptions
}

const option_cases = [
	OptionCase{'command token is dropped', ['pbgen', 'a.proto'], PbgenOptions{
		inputs: ['a.proto']
	}}
	OptionCase{'vpbgen token is dropped too', ['vpbgen', 'a.proto'], PbgenOptions{
		inputs: ['a.proto']
	}}
	OptionCase{'a bare -- is dropped', ['--', 'a.proto'], PbgenOptions{
		inputs: ['a.proto']
	}}
	OptionCase{'several inputs keep their order', ['a.proto', 'b.proto'], PbgenOptions{
		inputs: ['a.proto', 'b.proto']
	}}
	OptionCase{'all flags at once', ['-v', '-check', '-m', 'kv', '-o', 'c.v', '-grpc', 's.v', 'a.proto'], PbgenOptions{
		inputs:      ['a.proto']
		module_name: 'kv'
		codec_out:   'c.v'
		grpc_out:    's.v'
		check:       true
		verbose:     true
	}}
	OptionCase{'long spellings of the same flags', ['-module', 'kv', '-out', 'c.v', 'a.proto'], PbgenOptions{
		inputs:      ['a.proto']
		module_name: 'kv'
		codec_out:   'c.v'
	}}
	OptionCase{'help needs no input file', ['-h'], PbgenOptions{
		help: true
	}}
	OptionCase{'a flag value is consumed even when it starts with a dash', ['-o', '-weird.v', '-grpc',
		'-svc.v', 'a.proto'], PbgenOptions{
		inputs:    ['a.proto']
		codec_out: '-weird.v'
		grpc_out:  '-svc.v'
	}}
]

fn test_parse_options_accepted() {
	for c in option_cases {
		got := parse_options(c.raw) or { panic(err) }
		assert got == c.want, '${c.name}: got ${got}'
	}
}

// option_error returns the message parse_options rejects `raw` with, or an
// empty string when it accepts it.
fn option_error(raw []string) string {
	parse_options(raw) or { return err.msg() }
	return ''
}

fn test_parse_options_rejects_unknown_flag() {
	msg := option_error(['-nope', 'a.proto'])
	assert msg.contains('unknown option `-nope`'), msg
	assert msg.contains('usage: v pbgen'), msg
}

fn test_parse_options_rejects_missing_input() {
	assert option_error([]).contains('no .proto file given')
	// The flags alone are still not an input.
	assert option_error(['-check', '-v']).contains('no .proto file given')
}

fn test_parse_options_rejects_non_identifier_module_name() {
	// A module name that is a V keyword, or one containing a path separator,
	// would produce a file V cannot import. An empty name is *not* rejected
	// here: it means "derive the module name from the package".
	for bad in ['type', 'match', 'google.rpc', 'a/b', 'a-b', '3d', 'MyApi', 'myApi', '_api'] {
		msg := option_error(['-m', bad, 'a.proto'])
		assert msg.contains('cannot be a V module name'), 'for module name `${bad}`: ${msg}'
	}
}

fn test_check_module_name_rejects_a_digit_prefixed_filename_default() {
	f := parse_text('3d.proto', 'syntax = "proto3"; message Shape {}')!
	res := resolve_files([f], '')!
	if _ := check_module_name(res.module, res) {
		assert false, 'a numeric prefix cannot start a generated module name'
	} else {
		assert err.msg().contains('3d')
		assert err.msg().contains('`-m`')
	}
	check_module_name('shapes', res)!
}

fn test_is_v_module_name() {
	for good in ['kv', 'google_rpc', 'a', 'module_v1', 'bool', 'kv1'] {
		assert is_v_module_name(good), 'expected `${good}` to be a usable module name'
	}
	for bad in ['', 'type', 'fn', 'google.rpc', 'a/b', 'a-b', 'my mod', '3d', 'MyApi', 'myApi',
		'_api'] {
		assert !is_v_module_name(bad), 'expected `${bad}` not to be a usable module name'
	}
}

// NOTE: current behaviour, and a real gap. `v_keywords` in namer.v omits names
// that `token.is_keyword()` does treat as keywords, so neither is_v_keyword nor
// safe_field_name/safe_type_name escape them. The compiler rejects
// `true := 5` with "non-name `true` on left side of `:=`", so a proto field or
// message named after one of them yields generated V that does not compile.
// These assertions record today's answers so the list can be extended and this
// test updated when it is.
fn test_names_missing_from_v_keywords() {
	missing := ['true', 'nil', 'union', 'dump', 'global', 'shared', 'isreftype', 'likely', 'unlikely',
		'offsetof']
	for name in missing {
		assert !is_v_keyword(name), '`${name}` is expected to be missing from v_keywords today'
		assert safe_field_name(name) == name, '`${name}` is expected not to be escaped today'
	}
}

fn test_usage_lists_every_flag() {
	u := usage()
	assert u.starts_with('usage: v pbgen [options] <file.proto>...'), u
	for flag in ['-m <name>', '-o <file>', '-grpc <file>', '-check', '-v', '-h, --help'] {
		assert u.contains(flag), 'usage text is missing ${flag}'
	}
	assert u.contains('v pbgen -m kv -o kv/codec.v kv.proto'), u
	assert u.contains('rather than accepted: a `required` field'), u
}
