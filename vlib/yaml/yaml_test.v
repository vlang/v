module yaml

import os
import json2
import strings

enum Role {
	worker
	manager
}

struct Address {
	city string
	zip  int
}

struct AppConfig {
	name    string
	role    Role @[json: 'role']
	enabled bool
	ports   []int
	address Address
	notes   string
}

fn test_parse_doc_queries_and_block_scalars() ! {
	doc := parse_text('title: Example
config: { enabled: true, retries: 3 }
servers:
  - host: api.local
    ports: [80, 443]
  - host: jobs.local
quoted:
  "a.b": 7
notes: |
  first line
  second line
folded: >
  hello
  world
')!

	assert doc.value('title').string() == 'Example'
	assert doc.value('config.enabled').bool()
	assert doc.value('config.retries').int() == 3
	assert doc.value('servers[0].host').string() == 'api.local'
	assert doc.value('servers[0].ports[1]').int() == 443
	assert doc.value('quoted."a.b"').int() == 7
	assert doc.value('notes').string() == 'first line\nsecond line\n'
	assert doc.value('folded').string() == 'hello world\n'
}

fn test_generic_encode_decode_with_json_attrs() ! {
	config := AppConfig{
		name:    'worker'
		role:    .manager
		enabled: true
		ports:   [8080, 9090]
		address: Address{
			city: 'Springwood'
			zip:  1428
		}
		notes:   'line one\nline two'
	}

	encoded := encode(config)
	assert encoded.contains('"role": "manager"')
	assert encoded.contains('"address":')
	assert encoded.contains('- 8080')
	// The port must be written as an integer, not as `8080.0`.
	assert !encoded.contains('8080.0')

	decoded := decode[AppConfig](encoded)!
	assert decoded == config
}

fn test_file_helpers() ! {
	path := os.join_path(os.vtmp_dir(), 'yaml_test_${os.getpid()}.yml')
	defer {
		os.rm(path) or {}
	}
	config := AppConfig{
		name:    'batch11'
		role:    .worker
		enabled: false
		ports:   [7000]
		address: Address{
			city: 'Moscow'
			zip:  101000
		}
		notes:   'plain'
	}

	encode_file(path, config)!
	decoded := decode_file[AppConfig](path)!
	assert decoded == config

	doc := parse_file(path)!
	assert doc.value('name').string() == 'batch11'
	assert doc.value('role').string() == 'worker'
	assert doc.value('address.city').string() == 'Moscow'
}

struct Numbers {
	small    int
	port     u16
	big      u64
	smallest i64
	ratio    f64
	tenths   f32
	nested   []int
	by_name  map[string]int
}

// Integers must not be written as floats. `encode` used to route the JSON text
// through `json2.Any`, which decodes every number as an `f64`.
fn test_encode_keeps_integers_integral() ! {
	encoded := encode[Numbers](Numbers{5, 8080, 0, 0, 0.0, 0.0, [1, 2], {
		'a': 3
	}})
	doc := parse_text(encoded)!
	assert doc.value('small').type_name() != 'f64'
	assert doc.value('port').type_name() != 'f64'
	assert doc.value('nested[0]').type_name() != 'f64'
	assert doc.value('by_name.a').type_name() != 'f64'
	assert doc.value('small').int() == 5
	assert doc.value('port').int() == 8080
	assert !encoded.contains('5.0')
	assert !encoded.contains('8080.0')
}

// Values above 2^53 cannot survive a detour through `f64`.
fn test_encode_keeps_64_bit_integers_exact() ! {
	encoded := encode[Numbers](Numbers{0, 0, 18446744073709551615, -9223372036854775808, 0.0, 0.0, [], {}})
	assert encoded.contains('18446744073709551615')
	assert encoded.contains('-9223372036854775808')
	back := decode[Numbers](encoded)!
	assert back.big == u64(18446744073709551615)
	assert back.smallest == i64(-9223372036854775808)
}

// Floats are still written as floats.
fn test_encode_keeps_floats() ! {
	encoded := encode[Numbers](Numbers{0, 0, 0, 0, 1.5, 0.25, [], {}})
	doc := parse_text(encoded)!
	assert doc.value('ratio').type_name() == 'f64'
	assert doc.value('tenths').type_name() == 'f64'
	assert doc.value('ratio').f64() == 1.5
	assert doc.value('tenths').f64() == 0.25
	assert encoded.contains('1.5')
	assert encoded.contains('0.25')
}

// An empty collection used to be written on its own line, which the parser then
// rejected with "expected a mapping entry".
fn test_encode_keeps_empty_collections_readable() ! {
	encoded := encode[Numbers](Numbers{1, 2, 3, 4, 1.5, 2.5, [], {}})
	assert encoded.contains('[]')
	assert encoded.contains('{}')
	doc := parse_text(encoded)!
	assert doc.value('nested').array().len == 0
	assert doc.value('by_name').as_map().len == 0
}

fn test_to_yaml_of_empty_collections_is_reparseable() ! {
	// The plain `Any` path, which `encode` does not go through.
	doc := parse_text('a: []\nb: {}\nc: [[]]\n')!
	printed := doc.to_yaml()
	assert printed.contains('[]')
	assert printed.contains('{}')
	again := parse_text(printed)!
	assert again.value('a').array().len == 0
	assert again.value('b').as_map().len == 0
	assert again.value('c').array()[0].array().len == 0
}

fn test_encode_decode_round_trip_keeps_types() ! {
	original := Numbers{5, 8080, 18446744073709551615, -9223372036854775808, 1.5, 0.25, [
		1,
		2,
		3,
	], {
		'a': 4
	}}
	back := decode[Numbers](encode[Numbers](original))!
	assert back == original
}

fn test_encode_decode_round_trip_with_empty_collections() ! {
	original := Numbers{1, 2, 3, 4, 1.5, 2.5, [], {}}
	back := decode[Numbers](encode[Numbers](original))!
	assert back == original
}

// Edge-case coverage for parse_text + scalar parsing + serialization.

fn test_parse_strips_utf8_bom() ! {
	src := '\xef\xbb\xbfname: app\nport: 8080\n'
	doc := parse_text(src)!
	assert doc.value('name').string() == 'app'
	assert doc.value('port').int() == 8080
}

fn test_parse_normalizes_crlf_and_cr() ! {
	a := parse_text('a: 1\r\nb: 2\r\n')!
	assert a.value('a').int() == 1
	assert a.value('b').int() == 2
	b := parse_text('a: 1\rb: 2\r')!
	assert b.value('a').int() == 1
	assert b.value('b').int() == 2
}

const whitespace_documents = ['', '   ', '\n\n', '   \n  \n']!

fn test_parse_empty_and_whitespace_only_documents() ! {
	// Per YAML 1.2, a document with no content is the null node.
	for src in whitespace_documents {
		doc := parse_text(src)!
		assert doc.root is Null
	}
}

struct EmptyDecodeTarget {
	name string
	port int
}

const empty_decode_inputs = ['', '   ', '\n\n']!

fn test_decode_empty_document_yields_default_struct() ! {
	// An empty config file should decode to a zero-initialized struct, not
	// raise an error — even though the YAML root is Null per spec.
	for src in empty_decode_inputs {
		got := decode[EmptyDecodeTarget](src)!
		assert got.name == ''
		assert got.port == 0
	}
}

const null_keys = ['a', 'b', 'c', 'd', 'e']!

fn test_parse_null_variants() ! {
	doc := parse_text('
a: ~
b: null
c: Null
d: NULL
e:
')!
	for k in null_keys {
		v := doc.value(k)
		assert v is Null, '${k} should be Null, got ${typeof(v).name}'
	}
}

const yaml11_true_keys = ['t1', 't2', 't3', 't4', 't5', 't6', 't7']!
const yaml11_false_keys = ['f1', 'f2', 'f3', 'f4', 'f5', 'f6']!

fn test_parse_bool_yaml11_variants() ! {
	doc := parse_text('
t1: true
t2: True
t3: TRUE
t4: yes
t5: YES
t6: on
t7: On
f1: false
f2: False
f3: no
f4: NO
f5: off
f6: Off
')!
	for k in yaml11_true_keys {
		assert doc.value(k).bool(), '${k} should be true'
	}
	for k in yaml11_false_keys {
		assert !doc.value(k).bool(), '${k} should be false'
	}
}

fn test_parse_numeric_underscores_and_signs() ! {
	doc := parse_text('
a: 1_000_000
b: -42
c: +17
d: 1.5e10
e: -1.0e-5
')!
	assert doc.value('a').i64() == 1_000_000
	assert doc.value('b').int() == -42
	assert doc.value('c').u64() == 17
	assert doc.value('d').f64() == 1.5e10
	assert doc.value('e').f64() == -1.0e-5
}

fn test_parse_leading_underscore_as_string() ! {
	for value in ['_42', '-_1', '+_2', '_1.5'] {
		doc := parse_text('key: ${value}')!
		assert doc.value('key') is string
		assert doc.value('key').string() == value
	}
}

fn test_parse_quoted_string_escapes() ! {
	doc := parse_text('
a: "line1\\nline2"
b: "tab\\there"
c: "quote: \\""
d: "unicode: \\u00e9"
e: \'sing\'\'le\'
')!
	assert doc.value('a').string() == 'line1\nline2'
	assert doc.value('b').string() == 'tab\there'
	assert doc.value('c').string() == 'quote: "'
	assert doc.value('d').string() == 'unicode: é'
	assert doc.value('e').string() == "sing'le"
}

fn test_parse_comment_inside_quoted_string_is_preserved() ! {
	doc := parse_text('a: "value with # not a comment"\nb: real # comment trimmed\n')!
	assert doc.value('a').string() == 'value with # not a comment'
	assert doc.value('b').string() == 'real'
}

fn test_parse_nested_flow_style() ! {
	doc := parse_text('root: {a: [1, [2, 3], {b: c, d: [e, f]}], g: 4}\n')!
	assert doc.value('root.a[0]').int() == 1
	assert doc.value('root.a[1]').array().len == 2
	assert doc.value('root.a[2].b').string() == 'c'
	assert doc.value('root.a[2].d[1]').string() == 'f'
	assert doc.value('root.g').int() == 4
}

fn test_apostrophe_in_plain_flow_scalar() ! {
	doc := parse_text("a: [don't, stop]\nb: {name: O'Brien, quoted: 'it''s ]'}")!
	assert doc.value('a[0]').string() == "don't"
	assert doc.value('a[1]').string() == 'stop'
	assert doc.value('b.name').string() == "O'Brien"
	assert doc.value('b.quoted').string() == "it's ]"
}

fn test_quotes_inside_plain_flow_scalars() ! {
	for src, expected in {
		"[it's the '90s, x]":                         '["it\'s the \'90s","x"]'
		"[Guns N' Roses, best of the '80s]":          '["Guns N\' Roses","best of the \'80s"]'
		"{k: don't, y: class of '99}":                '{"k":"don\'t","y":"class of \'99"}'
		"[it's the 'x, y]\nb: 'z]'":                  '["it\'s the \'x","y"]'
		"[rock 'n roll, x]":                          '["rock \'n roll","x"]'
		"[it 's, x]":                                 '["it \'s","x"]'
		"{a: b 'c}":                                  '{"a":"b \'c"}'
		"[a:'b, c]":                                  '["a:\'b","c"]'
		"[:'b, c]":                                   '[":\'b","c"]'
		"[one\n  'two, x]":                           '["one \'two","x"]'
		"[say 'x\n  y', b]":                          '["say \'x y\'","b"]'
		'[5" disk, x]':                               '["5\\" disk","x"]'
		'{size: 5", b: 1}':                           '{"size":"5\\"","b":1}'
		'[x "y, z]':                                  '["x \\"y","z"]'
		'[one\n  "two, x]':                           '["one \\"two","x"]'
		'{don\'t: [5", \'x]\'], y: {it\'s: \'z}\'}}': '{"don\'t":["5\\"","x]"],"y":{"it\'s":"z}"}}'
	} {
		doc := parse_text('a: ${src}\n')!
		assert doc.value('a').to_json() == expected, src
	}
}

fn test_quoted_flow_scalars_at_node_starts() ! {
	for src, expected in {
		'[!!str \'x[\', &k \'y{\', &l !!str "z["]':          '["x[","y{","z["]'
		'[!!str\n  \'x[\', &k\n  "y{"]':                     '["x[","y{"]'
		"{&k 'x{': !!str 'y['}":                             '{"x{":"y["}'
		'{"a":\'b[\', \'c\':"d{", "e" :\'f[\'}':             '{"a":"b[","c":"d{","e":"f["}'
		'["a":\'b[\', \'c\':"d{"]':                          '[{"a":"b["},{"c":"d{"}]'
		'{a: \'b[\', c:\n  \'d{\', e: "f["\n  , g: \'h[\'}': '{"a":"b[","c":"d{","e":"f[","g":"h["}'
		'[plain, \'x[\', [y, \'z{\'], {k: "v["}, \'w[\']':   '["plain","x[",["y","z{"],{"k":"v["},"w["]'
		'[\'it\'\'s [\', "\\"[", \'x\n  [y\']':              '["it\'s [","\\"[","x [y"]'
	} {
		doc := parse_text('a: ${src}\n')!
		assert doc.value('a').to_json() == expected, src
	}
}

fn test_comments_after_quotes_in_multiline_flow_collections() ! {
	for src, expected in {
		"[\n  don't, # note\n  can't]":             '["don\'t","can\'t"]'
		'[\n  5", # "c" d\n  5"]':                  '["5\\"","5\\""]'
		"[\n  don't, # it's\n  y]":                 '["don\'t","y"]'
		"[\n  'm\n  n', # it's\n  z]":              '["m n","z"]'
		"[\n  it's, # ] [ {\n  # it's\n\n  'y']":   '["it\'s","y"]'
		'[\n  \'a # b\', "c # d", # it\'s\n  e#f]': '["a # b","c # d","e#f"]'
		'[\n  \'a\n  # b\', "c\n  # d"]':           '["a # b","c # d"]'
		"{\n  a: don't, # it's\n  b: 'x # y'\n  }": '{"a":"don\'t","b":"x # y"}'
		// The comment follows the opening line.
		"[don't, # note\n  can't]":                 '["don\'t","can\'t"]'
		"[don't, # it's [\n  y, z]":                '["don\'t","y","z"]'
	} {
		doc := parse_text('a: ${src}\n')!
		assert doc.value('a').to_json() == expected, src
	}
}

fn test_flow_scalars_with_letters_ending_in_a_space_byte() ! {
	// The last byte of `à` and `Р` is 0xA0, the last byte of `Å` and `х` is 0x85.
	for src, expected in {
		"[à 'n b, c]":                  '["à \'n b","c"]'
		'[voilà\'x, Å"y, Р\'z, х"]':    '["voilà\'x","Å\\"y","Р\'z","х\\""]'
		"[\n  à, # it's\n  х'\n  , Р]": '["à","х\'","Р"]'
		'{à: \'x[\', \'Å{\': "Р #х["}': '{"à":"x[","Å{":"Р #х["}'
	} {
		doc := parse_text('a: ${src}\n')!
		assert doc.value('a').to_json() == expected, src
	}
}

fn test_comments_on_the_first_line_of_flow_collections() ! {
	for src, expected in {
		'[80, # http\n  443]':                             '[80,443]'
		'[80,\t# http\n  443] # done':                     '[80,443]'
		'[ # "one\n  1, 2]':                               '[1,2]'
		"{ # it's }\n  k: 1, # ] {\n  j: 2}":              '{"k":1,"j":2}'
		'[{ # ] }\n  k: 1}, [ # [ {\n  2]]':               '[{"k":1},[2]]'
		'[a # b # c, "]\n  , d]':                          '["a","d"]'
		'[1, # one\n\n  # two ]\n  \t\n\n  2\n  # end\n]': '[1,2]'
		'["x # y", \'z # ]\', e#f, # "\n  g]':             '["x # y","z # ]","e#f","g"]'
		'["x # y\n  z", # w\n  g]':                        '["x # y z","g"]'
		"[1, 2] # it's [":                                 '[1,2]'
		'{k: "# 1"} # }':                                  '{"k":"# 1"}'
	} {
		assert parse_text('a: ${src}\nb: 1\n')!.to_json() == '{"a":${expected},"b":1}', src
		assert parse_text('- ${src}\n- k: ${src}\n')!.to_json() == '[${expected},{"k":${expected}}]', src
		assert parse_text('${src}\n')!.to_json() == expected, src
	}
	// A comment does not close the collection.
	for src in ['[80, # http ]', '{k: 1 # }', '[80, # http ]\n# 443]\n'] {
		if _ := parse_text(src) {
			assert false, src
		}
	}
}

fn test_flow_hash_after_letters_ending_in_a_space_byte() ! {
	// The last byte of `à` and `Р` is 0xA0, the last byte of `Å` is 0x85.
	for src, expected in {
		'[à#b]':                             '["à#b"]'
		'[à#b\n ]':                          '["à#b"]'
		'[voilà#1, b,\n  c, d]':             '["voilà#1","b","c","d"]'
		'[Р#1, Å#2, x: à#3]':                '["Р#1","Å#2",{"x":"à#3"}]'
		'{à#b: 1, Р#: Å#, Å: Р}':            '{"à#b":1,"Р#":"Å#","Å":"Р"}'
		'{à#b, k: à # c\n  , Å : 2}':        '{"à#b":null,"k":"à","Å":2}'
		'[&à x, *à, &Р#1 [y], *Р#1 , !Å 3]': '["x","x",["y"],["y"],3]'
		'{&Å à: 1, k: *Å, &àb "c": 2}':      '{"à":1,"k":"à","c":2}'
	} {
		assert parse_text('a: ${src}\n')!.to_json() == '{"a":${expected}}', src
	}
}

fn test_parse_block_scalar_literal_and_folded() ! {
	doc := parse_text('
literal: |
  line1
  line2

  line4
folded: >
  hello
  world


  next paragraph
')!
	assert doc.value('literal').string() == 'line1\nline2\n\nline4\n'
	assert doc.value('folded').string() == 'hello world\n\nnext paragraph\n'
}

fn test_literal_block_preserves_spaces_after_indentation() ! {
	doc := parse_text('a: |\n  x\n     \n  y\n \n  \n  z\nb: ok')!
	assert doc.value('a').string() == 'x\n   \ny\n\n\nz\n'
	assert doc.value('b').string() == 'ok'
}

fn test_folded_block_preserves_spaces_after_indentation() ! {
	doc := parse_text('a: >\n  x\n     \n  y\nb: ok\n')!
	assert doc.value('a').string() == 'x\n   \ny\n'
	assert doc.value('b').string() == 'ok'
	assert parse_text('a: >2-\n  x\n   \n')!.value('a').string() == 'x\n '
	assert parse_text('a: >\n  x\n  \n  y\n')!.value('a').string() == 'x\ny\n'
}

fn test_literal_block_without_detected_indentation() ! {
	doc := parse_text('a: |\n\nb: ok')!
	assert doc.value('a').string() == ''
	assert doc.value('b').string() == 'ok'
}

fn test_literal_block_chomping_preserves_whitespace_content() ! {
	doc := parse_text('a: |-\n  x\n   \n\nb: |+\n  y\n  \t \n\nc: ok')!
	assert doc.value('a').string() == 'x\n '
	assert doc.value('b').string() == 'y\n\t \n\n'
}

fn test_parse_rejects_tabs_in_indentation() {
	if _ := parse_text('a:\n\tb: 1\n') {
		assert false, 'tabs in indentation should error'
	} else {
		msg := err.msg()
		assert msg.contains('tabs are not supported')
		// Error must point at the offending line so the caller can locate it.
		// The tab is on line 2 of the input.
		assert msg.contains('line 2'), 'error should report line number, got: ${msg}'
	}
}

fn test_parse_rejects_unexpected_indentation_in_mapping() {
	if _ := parse_text('a: 1\n  b: 2\n') {
		assert false, 'over-indented mapping entry should error'
	} else {
		assert err.msg().contains('unexpected indentation')
	}
}

fn test_parse_json_superset_path() ! {
	// JSON-shaped input takes the json2 fast path in parse_text.
	doc := parse_text('{"a": [1, 2, {"b": "c"}], "d": null}')!
	assert doc.value('a[0]').int() == 1
	assert doc.value('a[2].b').string() == 'c'
	assert doc.value('d') is Null
}

fn test_parse_empty_inline_collections() ! {
	doc := parse_text('a: []\nb: {}\nc: [[]]\nd: [{}]\n')!
	assert doc.value('a').array().len == 0
	assert doc.value('b').as_map().len == 0
	assert doc.value('c').array().len == 1
	assert doc.value('d').array().len == 1
}

fn test_parse_deeply_nested_structure() ! {
	mut src := 'root:\n'
	mut indent := '  '
	for i in 0 .. 30 {
		src += '${indent}level${i}:\n'
		indent += '  '
	}
	src += '${indent}leaf: 42\n'
	doc := parse_text(src)!
	mut node := doc.value('root')
	for i in 0 .. 30 {
		node = node.value('level${i}')
	}
	assert node.value('leaf').int() == 42
}

fn nested_flow_array(depth int) string {
	return '['.repeat(depth) + ']'.repeat(depth)
}

fn nested_flow_object(depth int) string {
	return '{a:'.repeat(depth) + 'null' + '}'.repeat(depth)
}

fn nested_flow_mixed(depth int) string {
	mut src := ''
	for i in 0 .. depth {
		src += if i % 2 == 0 { '[' } else { '{a:' }
	}
	src += 'null'
	for i := depth - 1; i >= 0; i-- {
		src += if i % 2 == 0 { ']' } else { '}' }
	}
	return src
}

fn nested_block_mapping(depth int) string {
	mut src := ''
	mut indent := ''
	for i in 0 .. depth {
		if i == depth - 1 {
			src += '${indent}level${i}: value\n'
		} else {
			src += '${indent}level${i}:\n'
			indent += '  '
		}
	}
	return src
}

fn nested_block_sequence(depth int) string {
	mut src := ''
	for i in 0 .. depth {
		indent := '  '.repeat(i)
		if i == depth - 1 {
			src += '${indent}- value\n'
		} else {
			src += '${indent}-\n'
		}
	}
	return src
}

fn nested_block_sequence_with_inline_map(depth int) string {
	mut src := ''
	for i in 0 .. depth {
		indent := '  '.repeat(i)
		if i == depth - 1 {
			src += '${indent}- key: value\n'
		} else {
			src += '${indent}-\n'
		}
	}
	return src
}

fn nested_block_mapping_with_flow(block_depth int, flow_depth int) string {
	mut src := ''
	mut indent := ''
	for i in 0 .. block_depth {
		if i == block_depth - 1 {
			src += '${indent}level${i}: ${nested_flow_array(flow_depth)}\n'
		} else {
			src += '${indent}level${i}:\n'
			indent += '  '
		}
	}
	return src
}

fn nested_block_sequence_with_flow(block_depth int, flow_depth int) string {
	mut src := ''
	for i in 0 .. block_depth {
		indent := '  '.repeat(i)
		if i == block_depth - 1 {
			src += '${indent}- ${nested_flow_array(flow_depth)}\n'
		} else {
			src += '${indent}-\n'
		}
	}
	return src
}

fn nested_alias_chain(wrappers int) string {
	mut src := 'base: &a0 [0]\n'
	for i in 1 .. wrappers + 1 {
		src += 'node${i}: &a${i}\n  - *a${i - 1}\n'
	}
	return src
}

fn doubling_alias_expansion(levels int) string {
	mut src := 'base: &a0 [x]\n'
	for i in 1 .. levels + 1 {
		src += 'node${i}: &a${i}\n  - *a${i - 1}\n  - *a${i - 1}\n'
	}
	return src
}

fn large_string_alias_expansion() string {
	mut src := 'base: &base "${'x'.repeat(900_000)}"\n'
	for i in 0 .. 20 {
		src += 'copy${i}: *base\n'
	}
	return src
}

fn assert_nesting_error(src string, name string) {
	if _ := parse_text(src) {
		assert false, 'over-limit ${name} nesting should return a parse error'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

fn test_parse_maximum_nesting_depth() ! {
	parse_text(nested_flow_array(max_nesting_depth)) or {
		panic('flow arrays at the maximum nesting depth should parse: ${err.msg()}')
	}
	parse_text(nested_flow_object(max_nesting_depth)) or {
		panic('flow objects at the maximum nesting depth should parse: ${err.msg()}')
	}
	parse_text(nested_block_mapping(max_nesting_depth)) or {
		panic('block mappings at the maximum nesting depth should parse: ${err.msg()}')
	}
	parse_text(nested_block_sequence(max_nesting_depth)) or {
		panic('block sequences at the maximum nesting depth should parse: ${err.msg()}')
	}
	parse_text(nested_block_sequence_with_inline_map(max_nesting_depth - 1)) or {
		panic('inline mappings at the maximum nesting depth should parse: ${err.msg()}')
	}
}

fn test_parse_nesting_over_limit_returns_error() {
	assert_nesting_error(nested_flow_array(max_nesting_depth + 1), 'flow array')
	assert_nesting_error(nested_flow_object(max_nesting_depth + 1), 'flow object')
	assert_nesting_error(nested_flow_mixed(max_nesting_depth + 1), 'mixed flow')
	assert_nesting_error(nested_block_mapping(max_nesting_depth + 1), 'block mapping')
	assert_nesting_error(nested_block_sequence(max_nesting_depth + 1), 'block sequence')
	assert_nesting_error(nested_block_sequence_with_inline_map(max_nesting_depth), 'inline map')
}

fn test_parse_mixed_block_and_flow_nesting_uses_one_depth_budget() ! {
	block_depth := max_nesting_depth / 2
	flow_depth := max_nesting_depth - block_depth
	parse_text(nested_block_mapping_with_flow(block_depth, flow_depth)) or {
		panic('mixed block mapping and flow nesting at the limit should parse: ${err.msg()}')
	}
	assert_nesting_error(nested_block_mapping_with_flow(block_depth, flow_depth + 1), 'mixed block map and flow')
	parse_text(nested_block_sequence_with_flow(block_depth, flow_depth)) or {
		panic('mixed block sequence and flow nesting at the limit should parse: ${err.msg()}')
	}
	assert_nesting_error(nested_block_sequence_with_flow(block_depth, flow_depth + 1), 'mixed block sequence and flow')
}

fn test_parse_sibling_collections_do_not_accumulate_depth() ! {
	mut src := ''
	for key in ['left', 'right'] {
		src += '${key}:\n'
		mut indent := '  '
		branch_levels := max_nesting_depth - 1
		for i in 0 .. branch_levels {
			if i == branch_levels - 1 {
				src += '${indent}level${i}: value\n'
			} else {
				src += '${indent}level${i}:\n'
				indent += '  '
			}
		}
	}
	parse_text(src) or {
		panic('sibling block collections at the limit should parse: ${err.msg()}')
	}
	flow := nested_flow_array(max_nesting_depth - 1)
	parse_text('left: ${flow}\nright: ${flow}\n') or {
		panic('sibling flow collections at the limit should parse: ${err.msg()}')
	}
}

fn test_parse_entry_points_return_nesting_error() ! {
	src := nested_flow_array(max_nesting_depth + 1)
	assert_nesting_error(src, 'parse_text')
	if _ := decode[int](src) {
		assert false, 'decode should propagate the nesting error'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
	path := os.join_path(os.vtmp_dir(), 'yaml_nested_${os.getpid()}.yml')
	defer {
		os.rm(path) or {}
	}
	os.write_file(path, src)!
	if _ := parse_file(path) {
		assert false, 'parse_file should propagate the nesting error'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
	if _ := decode_file[int](path) {
		assert false, 'decode_file should propagate the nesting error'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

fn test_alias_expansion_depth_is_bounded() ! {
	// The root map, 62 alias-wrapping arrays, and base array total 64 collections.
	doc := parse_text(nested_alias_chain(max_nesting_depth - 2))!
	assert doc.to_json().len > 0
	assert doc.to_yaml().len > 0

	// One more wrapper builds a 65-deep semantic tree from shallow sibling YAML.
	src := nested_alias_chain(max_nesting_depth - 1)
	if _ := parse_text(src) {
		assert false, 'over-limit alias expansion should fail before returning a document'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
	if _ := decode[map[string]int](src) {
		assert false, 'decode should propagate over-limit alias expansion'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

fn test_alias_expansion_size_is_bounded() {
	src := doubling_alias_expansion(20)
	assert src.len < 1000
	if _ := parse_text(src) {
		assert false, 'exponential alias expansion should fail before returning a document'
	} else {
		assert err.msg().contains('alias expansion exceeds')
	}
}

fn test_alias_expansion_output_size_is_bounded() {
	src := large_string_alias_expansion()
	assert src.len < 1_000_000
	if _ := parse_text(src) {
		assert false, 'alias-expanded output above the byte budget should fail before returning a document'
	} else {
		assert err.msg().contains('alias expansion exceeds the maximum output size')
	}
}

fn test_alias_expansion_node_count_is_bounded() {
	item_count := int(max_alias_expanded_nodes / 2)
	mut builder := strings.new_builder(item_count * 6 + 32)
	builder.write_string('base: &base\n')
	for _ in 0 .. item_count {
		builder.write_string('  - x\n')
	}
	builder.write_string('copy: *base\n')
	src := builder.str()
	if _ := parse_text(src) {
		assert false, 'alias-expanded node count above the limit should fail before returning a document'
	} else {
		assert err.msg().contains('alias expansion exceeds the maximum node count')
	}
}

fn test_alias_output_sizes_handle_escaped_strings_unicode_and_numbers() ! {
	src := 'base: &base
  "k\\\"": "q\\\" \\\\ \\n \\t \\u0001 café 😀"
  number: 12345
  items:
    - first
    -
      - second
      - []
copy: *base
empty_array: &empty_array []
empty_map: &empty_map {}
array_copy: *empty_array
map_copy: *empty_map
'
	doc := parse_text(src)!
	json := doc.to_json()
	assert json.len == json2.encode(json2.decode[json2.Any](json)!).len
	yaml_text := doc.to_yaml()
	mut budget := AliasExpansionBudget{
		max_nodes:       max_alias_expanded_nodes
		max_output_size: u64(src.len) + max_alias_expanded_output_extra
	}
	validate_alias_expansion(doc.root, 0, 0, mut budget)!
	assert budget.json_size == u64(json.len)
	assert budget.yaml_size == u64(yaml_text.len)
	roundtrip := parse_text(yaml_text)!
	assert roundtrip.to_json().len == json.len
}

fn test_encode_deep_values_preserves_json_output() ! {
	mut value := Any(0)
	for _ in 0 .. max_nesting_depth + 1 {
		value = Any([value])
	}
	encoded := encode(value)
	assert encoded != ''
	parsed := json2.decode[json2.Any](encoded)!
	assert parsed is []json2.Any
	if _ := parse_text(encoded) {
		assert false, 'the parser should retain its nesting limit for encoded output'
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
	path := os.join_path(os.vtmp_dir(), 'yaml_deep_encode_${os.getpid()}.yml')
	defer {
		os.rm(path) or {}
	}
	encode_file(path, value)!
	from_file := os.read_file(path)!
	assert from_file == encoded
	parsed_from_file := json2.decode[json2.Any](from_file)!
	assert parsed_from_file is []json2.Any
}

fn test_to_yaml_roundtrip_preserves_structure() ! {
	src := 'name: app
servers:
  - host: a
    port: 1
  - host: b
    port: 2
'
	doc := parse_text(src)!
	yaml_text := doc.to_yaml()
	doc2 := parse_text(yaml_text)!
	assert doc2.value('name').string() == 'app'
	assert doc2.value('servers[0].host').string() == 'a'
	assert doc2.value('servers[1].port').int() == 2
}

fn test_to_yaml_is_stable_across_many_calls() ! {
	// Anti-regression for a real crash that used to surface only after many
	// repeated `to_yaml` calls on the same Doc (sumtype recursion through the
	// json2.Any rebuild path under -prod -gc boehm). 1000 iterations are
	// enough to flush the original failure mode without bloating CI runtime.
	doc := parse_text('
name: my-app
version: 1.2.3
servers:
  - host: a
    port: 1
  - host: b
    port: 2
features:
  enable_cache: true
  enable_metrics: true
')!
	first := doc.to_yaml()
	for _ in 0 .. 1000 {
		assert doc.to_yaml() == first
	}
}

fn test_to_json_emits_valid_json_for_unicode() ! {
	doc := parse_text('a: "café"\nb: "中文"\n')!
	out := doc.to_json()
	// Re-parse the output instead of asserting on a substring: this catches
	// real corruption of the strings, while staying agnostic to whitespace
	// and key ordering choices in the emitter.
	parsed := json2.decode[json2.Any](out)!
	mapped := parsed as map[string]json2.Any
	a := mapped['a'] or { return error('missing key a in re-parsed output') }
	b := mapped['b'] or { return error('missing key b in re-parsed output') }
	assert a.str() == 'café'
	assert b.str() == '中文'
}

fn test_to_json_escapes_special_chars() ! {
	doc := parse_text('a: "tab\there"\nb: "quote: \\""\n')!
	out := doc.to_json()
	parsed := json2.decode[json2.Any](out)!
	mapped := parsed as map[string]json2.Any
	a := mapped['a'] or { return error('missing key a in re-parsed output') }
	b := mapped['b'] or { return error('missing key b in re-parsed output') }
	assert a.str() == 'tab\there'
	assert b.str() == 'quote: "'
}

fn test_to_yaml_quotes_keys_consistently() ! {
	doc := parse_text('plain: 1\n"a.b": 2\n')!
	out := doc.to_yaml()
	// Both keys go through yaml_quote_string -> json.encode, so both end up
	// quoted. This guards against a future change that would silently switch
	// to plain-style and break round-tripping for keys containing dots.
	assert out.contains('"plain":')
	assert out.contains('"a.b":')
}

fn test_value_quoted_key_with_brackets() ! {
	doc := parse_text('
"a[0]": 5
a: [[10, 11], 20]
"d[0]": [7, {"g[1]": 9}]
"é[0]": 12
"é": [13, 14]
')!
	assert doc.value('"a[0]"').int() == 5
	assert doc.value("'a[0]'").int() == 5
	assert doc.value('"d[0]"[0]').int() == 7
	assert doc.value('"d[0]".[1]."g[1]"').int() == 9
	assert doc.value('"é[0]"').int() == 12
	// Brackets outside of the quotes still select array elements.
	assert doc.value('a[0][1]').int() == 11
	assert doc.value('"a"[0][1]').int() == 11
	assert doc.value('"a".[1]').int() == 20
	assert doc.value('é[1]').int() == 14
	assert doc.value('"a[1]"') is Null
	root := parse_text('[1, 2]')!
	assert root.value('[0]').int() == 1
	if value := root.value_opt('"[0]"') {
		assert false, 'expected an error for a quoted index, got ${value}'
	}
}

fn test_value_keys_starting_with_a_control_character() ! {
	doc := parse_text('"\\x01ctl": 20\n"\\x01l": [21, 22]\nctl: 1\n')!
	assert doc.value('\x01ctl').int() == 20
	assert doc.value('"\x01ctl"').int() == 20
	assert doc.value('\x01l[1]').int() == 22
	assert doc.value('ctl').int() == 1
}

fn test_value_returns_null_for_missing_path() ! {
	doc := parse_text('a: 1\nb:\n  c: 2\n')!
	assert doc.value('z') is Null
	assert doc.value('a.does.not.exist') is Null
	assert doc.value('b.c.d') is Null
}

fn test_value_opt_errors_on_missing() ! {
	doc := parse_text('a: 1\n')!
	if _ := doc.value_opt('z') {
		assert false, 'expected error for missing key'
	}
}

fn test_value_returns_null_on_array_out_of_bounds() ! {
	doc := parse_text('a: [1, 2, 3]\n')!
	assert doc.value('a[99]') is Null
}

fn test_value_follows_chained_array_indices() ! {
	doc := parse_text('[["a","b"],["c",["d","e"]]]')!
	assert doc.value('[0][1]').string() == 'b'
	assert doc.value('[1][1][0]').string() == 'd'
	assert doc.value('[0]').to_json() == '["a","b"]'
	nested := parse_text('grid: [[1, 2], [3, {name: x}]]\n')!
	assert nested.value('grid[1][0]').int() == 3
	assert nested.value('grid[1][1].name').string() == 'x'
	assert nested.value('grid[1].[0]').int() == 3
}

fn test_value_opt_errors_on_missing_chained_array_index() ! {
	doc := parse_text('[["a","b"]]')!
	nested := parse_text('grid: [[1, 2]]\n')!
	for key in ['[0][99]', '[99][0]', '[0][0][0]'] {
		if value := doc.value_opt(key) {
			assert false, 'expected an error for ${key}, got ${value}'
		}
		if value := nested.value_opt('grid${key}') {
			assert false, 'expected an error for grid${key}, got ${value}'
		}
	}
}

fn test_value_rejects_invalid_array_indices() ! {
	doc := parse_text('a: [10, 20, [30, 31]]\nm: {n: [{o: 1}, {o: 2}]}\n')!
	for key in ['a[x]', 'a[]', 'a[+1]', 'a[-1]', 'a[ 1 ]', 'a[1', 'a[', 'a[0x1]', 'a[0_1]', 'a[1e0]',
		'a[3]', 'a[4294967296]', 'a[18446744073709551616]', 'a[2][x]', 'a[2][1', 'a[0]z', 'a[1]]',
		'a[2]z[1]', 'a[2] [1]', 'a[2]][1]', 'a[[1]]', 'm.n[x].o', 'm.n[1]o'] {
		assert doc.value(key) is Null, key
		if value := doc.value_opt(key) {
			assert false, 'expected an error for ${key}, got ${value}'
		}
	}
	root := parse_text('[1, 2]')!
	for key in ['[x]', '[]', '[0]z'] {
		assert root.value(key) is Null, key
		if value := root.value_opt(key) {
			assert false, 'expected an error for ${key}, got ${value}'
		}
	}
	assert doc.value('a[1]').int() == 20
	assert doc.value('a[01]').int() == 20
	assert doc.value('a[2][1]').int() == 31
	assert doc.value('a[2].[1]').int() == 31
	assert doc.value('a.[2].[1]').int() == 31
	assert doc.value('m.n[1].o').int() == 2
	assert doc.value('m.n[1]..o').int() == 2
	assert root.value('[0]').int() == 1
}

fn test_parse_skips_yaml_directives() ! {
	// `%YAML`, `%TAG`, and any other `%`-prefixed directive line is consumed
	// without becoming part of the document.
	doc := parse_text('%YAML 1.2\n%TAG !e! tag:example.com,2000:app/\n---\nname: app\n')!
	assert doc.value('name').string() == 'app'
}

fn test_parse_anchor_and_alias_resolution() ! {
	// `&id` registers the value, `*id` returns the same value at use sites.
	doc := parse_text('a: &x hello\nb: *x\nlist:\n  - &y 42\n  - *y\n')!
	assert doc.value('a').string() == 'hello'
	assert doc.value('b').string() == 'hello'
	assert doc.value('list[0]').int() == 42
	assert doc.value('list[1]').int() == 42
}

const undefined_alias_documents = ['*missing', 'copy: *missing', '- *missing', '[*missing]',
	'{copy: *missing}', 'copy: *missing\nbase: &missing 1']!

fn test_parse_rejects_undefined_aliases() {
	for src in undefined_alias_documents {
		if _ := parse_text(src) {
			assert false, 'accepted undefined alias in ${src}'
		} else {
			assert err.msg() == "yaml: undefined alias '*missing'"
		}
	}
}

fn test_parse_resolves_aliases_inside_flow_collections() ! {
	root := parse_text('[&n 7, *n]')!
	assert root.value('[1]').int() == 7

	doc := parse_text('base: &n 7\ncopy: [*n, &f {key: 8}, *f]\nlast: *f')!
	assert doc.value('copy[0]').int() == 7
	assert doc.value('copy[1].key').int() == 8
	assert doc.value('copy[2].key').int() == 8
	assert doc.value('last.key').int() == 8
}

fn test_flow_root_enforces_alias_expansion_depth() {
	mut src := '[&a0 [0]'
	for i in 1 .. max_nesting_depth {
		src += ', &a${i} [*a${i - 1}]'
	}
	assert_nesting_error(src + ']', 'flow alias expansion')
}

fn test_parse_accepts_one_document_with_markers() ! {
	doc := parse_text('# prefix\n--- # start\nname: app\n... # end\n\n# suffix\n')!
	assert doc.value('name').string() == 'app'

	inline_doc := parse_text('--- [1, 2]\n...\n')!
	assert inline_doc.value('[0]').int() == 1
	assert inline_doc.value('[1]').int() == 2

	with_suffixes := parse_text('--- app\n... # first suffix\n...\n# end\n')!
	assert with_suffixes.root.string() == 'app'

	empty_doc := parse_text('---\n...\n')!
	assert empty_doc.root is Null

	folded := parse_text('message: >\n  alpha\n  ---\n  omega\n...\n')!
	assert folded.value('message').string() == 'alpha --- omega\n'

	plain := parse_text('alpha\n  ...\n  omega\n...\n')!
	assert plain.root.string() == 'alpha ... omega'
}

const multiple_document_streams = ['left: 1\n--- # second document\nright: 2\n', 'left: 1\n--- right: 2',
	'- 1\n---\n- 2', '[1]\n--- [2]', 'scalar\n---\nother', '---\n---']!

fn test_parse_rejects_additional_documents() {
	for src in multiple_document_streams {
		if _ := parse_text(src) {
			assert false, 'accepted a second document in ${src}'
		} else {
			assert err.msg() == 'yaml: multiple documents are not supported on line 2'
		}
	}
}

const content_after_end_marker = ['left: 1\n... # end\n# comment\nright: 2\n',
	'left: 1\n...\n\n--- right: 2']!

fn test_parse_rejects_content_after_document_end() {
	for src in content_after_end_marker {
		if _ := parse_text(src) {
			assert false, 'accepted content after document end in ${src}'
		} else {
			assert err.msg() == 'yaml: unexpected content after document end on line 4'
		}
	}
	if _ := parse_text('left: 1\n... right: 2') {
		assert false, 'accepted content on the same line as the document end'
	} else {
		assert err.msg() == 'yaml: unexpected content after document end on line 2'
	}
}

const flow_collections_across_markers = ['[left,\n---\nright]', 'value: [left,\n...\nright]']!

fn test_flow_collection_cannot_continue_across_document_markers() {
	for src in flow_collections_across_markers {
		if _ := parse_text(src) {
			assert false, 'accepted a document marker inside a flow collection'
		} else {
			assert err.msg() == 'yaml: unterminated flow collection'
		}
	}
}

const duplicate_key_documents = ["key:\n'key': 2\n", '- key: 1\n  key: 2\n']!

fn test_parse_rejects_duplicate_mapping_keys() {
	for src in duplicate_key_documents {
		if _ := parse_text(src) {
			assert false, 'accepted duplicate block key in ${src}'
		} else {
			assert err.msg() == "yaml: duplicate mapping key 'key' on line 2"
		}
	}
	if _ := parse_text('{key: 1, "key": 2}') {
		assert false, 'accepted duplicate flow key'
	} else {
		assert err.msg() == "yaml: duplicate mapping key 'key' in flow mapping"
	}
}

fn test_parse_allows_repeated_keys_in_distinct_mappings() ! {
	doc := parse_text('first: {same: 1}\nsecond: {same: 2}\n')!
	assert doc.value('first.same').int() == 1
	assert doc.value('second.same').int() == 2
}

fn test_parse_file_happy_path() ! {
	path := os.join_path(os.vtmp_dir(), 'yaml_pf_${os.getpid()}.yml')
	defer {
		os.rm(path) or {}
	}
	os.write_file(path, 'name: app\nport: 8080\n')!
	doc := parse_file(path)!
	assert doc.value('name').string() == 'app'
	assert doc.value('port').int() == 8080
}

fn test_parse_file_returns_error_on_missing_path() {
	missing := os.join_path(os.vtmp_dir(), 'yaml_does_not_exist_${os.getpid()}.yml')
	if _ := parse_file(missing) {
		assert false, 'parse_file on missing path should error'
	}
}

fn test_parse_flow_collection_spanning_multiple_lines() ! {
	// Flow `[ ]` and `{ }` may wrap across lines; the parser must accumulate
	// until brackets balance.
	doc := parse_text('arr: [\n  1,\n  2,\n  3\n]\n')!
	assert doc.value('arr').array().len == 3
	assert doc.value('arr[2]').int() == 3
	doc2 := parse_text('obj: {\n  a: 1,\n  b: 2\n}\n')!
	assert doc2.value('obj.a').int() == 1
	assert doc2.value('obj.b').int() == 2
}

fn test_hash_inside_a_plain_scalar_is_not_a_comment() ! {
	// YAML starts a comment only at a `#` that begins the line or follows white space
	doc := parse_text('ref: net.arxml#Body\nlist:\n  - a#b\n  - c # comment\nlead: x\t# tab comment\n# whole line\n')!
	assert doc.value('ref').string() == 'net.arxml#Body'
	items := doc.value('list').array()
	assert items[0].string() == 'a#b'
	assert items[1].string() == 'c'
	assert doc.value('lead').string() == 'x'
}

fn test_comment_after_plain_scalar_quote_or_bracket_is_trimmed() ! {
	doc := parse_text("a: don't # note\nb: foo [bar # baz\n")!
	assert doc.value('a').string() == "don't"
	assert doc.value('b').string() == 'foo [bar'
}

fn test_comment_inside_quoted_or_flow_scalar_is_preserved() ! {
	doc := parse_text('a: "foo # note"\nb: [foo, "bar # baz"]\n')!
	assert doc.value('a').string() == 'foo # note'
	assert doc.value('b[1]').string() == 'bar # baz'
}

fn test_quoted_hash_after_scalar_start_is_preserved() ! {
	for src, expected in {
		// tags and anchors
		'a: !!str "x # y"':                    '{"a":"x # y"}'
		'a: !<tag:yaml.org,2002:str> "x # y"': '{"a":"x # y"}'
		'a: &k "x # y" # c':                   '{"a":"x # y"}'
		'- &k [a, "b # c"]':                   '[["a","b # c"]]'
		'&k "a # b": 1':                       '{"a # b":1}'
		'--- &a "x # y"':                      '"x # y"'
		'v: [!!str "x # y"]':                  '{"v":["x # y"]}'
		// explicit keys
		'? "a # b"\n: 1':                      '{"a # b":1}'
		'? a\n: "z # w"':                      '{"a":"z # w"}'
		// JSON-style keys
		'v: {"a":"x # y"}':                    '{"v":{"a":"x # y"}}'
		'--- {"a":"x # y"}':                   '{"a":"x # y"}'
		'v: {"a":["x # y"]}':                  '{"v":{"a":["x # y"]}}'
		'v: {a: 1,"b":"c # d"}':               '{"v":{"a":1,"b":"c # d"}}'
		'v: {a:["x # y"]}':                    '{"v":{"a":["x # y"]}}'
	} {
		assert parse_text(src + '\n')!.to_json() == expected, src
	}
}

fn test_comment_after_quote_inside_plain_scalar_is_trimmed() ! {
	for src, expected in {
		'a: b, "c # d':          '{"a":"b, \\"c"}'
		'- a - "b # c':          '["a - \\"b"]'
		'- a ? "b # c':          '["a ? \\"b"]'
		'a: b &c "d # e':        '{"a":"b &c \\"d"}'
		'a: b:"c # d':           '{"a":"b:\\"c"}'
		'a: -"b # c':            '{"a":"-\\"b"}'
		'a: b], [c # d':         '{"a":"b], [c"}'
		'a: [b] # c ]':          '{"a":["b"]}'
		'a: à "b # c':           '{"a":"à \\"b"}'
		'v: [a:"b", "c # d"] #': '{"v":["a:\\"b\\"","c # d"]}'
	} {
		assert parse_text(src + '\n')!.to_json() == expected, src
	}
}

fn test_parse_compact_nested_sequence() ! {
	// `- - a` opens a sequence inside a sequence entry on the same line; its next
	// entries line up with the inner `-`, so it must not read as bad indentation
	doc := parse_text('pairs:\n  - - domain.site\n    - 1\n  - - b\n    - 2\n')!
	assert doc.to_json() == '{"pairs":[["domain.site",1],["b",2]]}'
	deep := parse_text('- - - x\n    - y\n  - z\n- w\n')!
	assert deep.to_json() == '[[["x","y"],"z"],"w"]'
	assert parse_text('- -\n  - b\n')!.to_json() == '[[null,"b"]]'
	assert parse_text('- - a: 1\n    b: 2\n  - c\n')!.to_json() == '[[{"a":1,"b":2},"c"]]'
	assert parse_text('-   - a # comment\n    - b\n')!.to_json() == '[["a","b"]]'
	assert parse_text('- -1\n- - -2\n')!.to_json() == '[-1,[-2]]'
}

fn test_block_sequence_at_the_indentation_of_its_key() ! {
	// YAML 1.2 §8.2.3: a sequence may be indented like the key it belongs to
	// (`key:\n- item`), the form PyYAML writes by default.
	doc := parse_text('a:\n  b:\n  - x\n  - y\n  c: 1\n')!
	assert doc.value('a.b').array().len == 2
	assert doc.value('a.b[0]').string() == 'x'
	assert doc.value('a.b[1]').string() == 'y'
	assert doc.value('a.c').int() == 1
	top := parse_text('a:\n- x\nb: 1\n')!
	assert top.value('a').array().len == 1
	assert top.value('a[0]').string() == 'x'
	assert top.value('b').int() == 1
	// A comment or blank line between the key and its sequence, and a bare `-`.
	gap := parse_text('a:\n# note\n\n-\n- y\n')!
	items := gap.value('a').array()
	assert items.len == 2
	assert items[0] is Null
	assert items[1].string() == 'y'
	// An empty value followed by a sibling key stays null.
	empty := parse_text('a:\nb: 1\n')!
	assert empty.value('a') is Null
	assert empty.value('b').int() == 1
	anchored := parse_text('a: &l\n- x\nb: *l\n')!
	assert anchored.value('b[0]').string() == 'x'
}

fn test_block_sequence_at_key_indentation_with_mapping_items() ! {
	doc := parse_text('buses:\n- name: CAN1\n  ids:\n  - 1\n  - 2\n  rate: 500\n- name: CAN2\nend: true\n')!
	buses := doc.value('buses').array()
	assert buses.len == 2
	assert doc.value('buses[0].name').string() == 'CAN1'
	assert doc.value('buses[0].ids').array().len == 2
	assert doc.value('buses[0].ids[1]').int() == 2
	assert doc.value('buses[0].rate').int() == 500
	assert doc.value('buses[1].name').string() == 'CAN2'
	assert doc.value('end').bool()
	// The same form inside a sequence item's own mapping.
	item := parse_text('- a:\n  - x\n  b: 1\n- c\n')!
	assert item.value('[0].a[0]').string() == 'x'
	assert item.value('[0].b').int() == 1
	assert item.value('[1]').string() == 'c'
}

fn nested_indentless_mapping_sequence(pairs int) string {
	mut src := 'key0:\n'
	for i in 1 .. pairs {
		src += '${'  '.repeat(i - 1)}- key${i}:\n'
	}
	return src + '${'  '.repeat(pairs - 1)}- leaf\n'
}

fn test_indentless_sequences_share_the_existing_nesting_budget() ! {
	// Each pair contributes one mapping and one sequence to the depth budget.
	parse_text(nested_indentless_mapping_sequence(max_nesting_depth / 2))!
	assert_nesting_error(nested_indentless_mapping_sequence(max_nesting_depth / 2 + 1),
		'indentless mapping/sequence')
	assert parse_text('left:\n- x\nright:\n- y\n')!.to_json() == '{"left":["x"],"right":["y"]}'
}

fn test_indentless_sequence_lookahead_respects_document_end() ! {
	doc := parse_text('items:\n# same indentation\n- first\n...\n')!
	assert doc.value('items').array()[0].string() == 'first'
	if _ := parse_text('items:\n...\n- next\n') {
		assert false, 'a sequence after the document end must be rejected'
	} else {
		assert err.msg().contains('unexpected content after document end')
	}
}

fn test_block_scalar_indentation_and_folding() ! {
	for header in ['|0', '>11', '|2+1', '>--'] {
		if _ := parse_text('a: ${header}\n  text') {
			assert false
		}
	}
	assert parse_text('a: |+\nb: 1')!.value('a').string() == ''
	assert parse_text('a: |+\n\nb: 1')!.value('a').string() == '\n'
	assert parse_text('- |1\n  explicit')!.value('[0]').string() == ' explicit\n'
	assert parse_text('|\n  text\n\n # Comment')!.root.string() == 'text\n'
	assert parse_text('--- >\nline1\nline2\n...')!.root.string() == 'line1 line2\n'
	assert parse_text('a: >2\n   more indented\n  regular')!.value('a').string() == ' more indented\nregular\n'
	assert parse_text('a: >\n  x\n\n    y\n    z\n\n  w')!.value('a').string() == 'x\n\n  y\n  z\n\nw\n'
}

fn test_comment_after_quoted_scalar() ! {
	for quote in ['"', "'"] {
		x := '${quote}x\n  y${quote}'
		for trailing in ['', ' ', '\t', ' \t ', ' # c', '\t# c', ' #', ' # say "hi"', " # it's 'c'"] {
			assert parse_text('a: ${x}${trailing}\nb: 1\n')!.to_json() == '{"a":"x y","b":1}'
			assert parse_text('a: ${quote}x${quote}${trailing}\nb: 1\n')!.to_json() == '{"a":"x","b":1}'
		}
		assert parse_text('- ${x} # c\n- 2\n')!.to_json() == '["x y",2]'
		assert parse_text('- - ${x} # c\n  - 2\n')!.to_json() == '[["x y",2]]'
		assert parse_text('- k: ${x} # c\n  j: 2\n')!.to_json() == '[{"k":"x y","j":2}]'
		assert parse_text('a:\n  ${x} # c\nb: 1\n')!.to_json() == '{"a":"x y","b":1}'
		assert parse_text('? a\n: ${x} # c\nb: 1\n')!.to_json() == '{"a":"x y","b":1}'
		assert parse_text('a: &k ${x} # c\nb: *k\n')!.to_json() == '{"a":"x y","b":"x y"}'
		assert parse_text('a: !!str ${x} # c\nb: 1\n')!.to_json() == '{"a":"x y","b":1}'
		assert parse_text('${x} # c\n')!.root.string() == 'x y'
		assert parse_text('--- ${x} # c\n...\n')!.root.string() == 'x y'
		assert parse_text('a: ${quote}x\r\n  y${quote} # c\r\nb: 1\r\n')!.to_json() == '{"a":"x y","b":1}'
		// A `#` inside the quotes is text.
		assert parse_text('a: ${quote}x\n  # y${quote} # c')!.value('a').string() == 'x # y'
	}
	// Escaped quotes do not end the scalar.
	assert parse_text('a: "x\n  y\\" # n\n  z" # c')!.value('a').string() == 'x y" # n z'
	assert parse_text("a: 'x\n  y'' # n\n  z' # c")!.value('a').string() == "x y' # n z"
}

fn test_text_after_quoted_scalar_is_rejected() {
	for quote in ['"', "'"] {
		for scalar in ['${quote}${quote}', '${quote}x${quote}', '${quote}x\n  y${quote}'] {
			for trailing in ['#', '#c', '#c${quote}', ' z', 'z', ' z # c', ' ${quote}z${quote}'] {
				for prefix in ['a: ', '- ', '- k: ', ''] {
					src := '${prefix}${scalar}${trailing}\n'
					if _ := parse_text(src) {
						assert false, 'expected an error for: ${src}'
					}
				}
			}
		}
	}
}

fn test_quoted_line_folding_at_boundaries() ! {
	assert parse_text('a: "\n\n  x"')!.value('a').string() == '\nx'
	assert parse_text("a: 'x\n  \n  '")!.value('a').string() == 'x\n'
	assert parse_text('a: "\n  "')!.value('a').string() == ' '
	assert parse_text("a: '\n  \n  \n  '")!.value('a').string() == '\n\n'
	assert parse_text('a: "\n  x\n  y\n  "')!.value('a').string() == ' x y '
}

fn test_double_quoted_yaml_escapes() ! {
	assert parse_text('a: "x\\\n\n  y"')!.value('a').string() == 'x\ny'
	assert parse_text('a: "x\\\n\n  \n  y"')!.value('a').string() == 'x\n\ny'
	assert parse_text(r'a: "x\ y\x41\xE9"')!.value('a').string() == 'x yAé'
	assert parse_text('a: "x\\\ty"')!.value('a').string() == 'x\ty'
	assert parse_text('a: "x\\\n  y"')!.value('a').string() == 'xy'
	assert parse_text('a: ["x\\\n  y"]')!.value('a[0]').string() == 'xy'
	assert parse_text('a: "x\\\\\n  y"')!.value('a').string() == 'x\\ y'
	for input in [r'"\x"', r'"\x0"', r'"\xG1"'] {
		if _ := parse_text(input) {
			assert false
		}
	}
}

fn test_double_quoted_control_and_unicode_escapes() ! {
	for escape, expected in {
		r'\0':         [u8(0)]
		r'\a':         [u8(0x07)]
		r'\v':         [u8(0x0b)]
		r'\e':         [u8(0x1b)]
		r'\N':         [u8(0xc2), 0x85]
		r'\_':         [u8(0xc2), 0xa0]
		r'\L':         [u8(0xe2), 0x80, 0xa8]
		r'\P':         [u8(0xe2), 0x80, 0xa9]
		r'\U00000041': [u8(0x41)]
		r'\U0000D7FF': [u8(0xed), 0x9f, 0xbf]
		r'\U0000E000': [u8(0xee), 0x80, 0x80]
		r'\U0001F600': [u8(0xf0), 0x9f, 0x98, 0x80]
		r'\U0010FFFF': [u8(0xf4), 0x8f, 0xbf, 0xbf]
	} {
		text := expected.bytestr()
		// The escape ends the first string and is followed by text in the second.
		assert parse_text('a: "x${escape}"')!.value('a').string().bytes() == 'x${text}'.bytes()
		assert parse_text('a: "${escape}1"')!.value('a').string().bytes() == '${text}1'.bytes()
		assert parse_text('a: ["${escape}", b]')!.value('a[0]').string().bytes() == expected
		doc := parse_text('"k${escape}": "v${escape}"')!
		assert doc.root.as_map()['k${text}']!.string() == 'v${text}'
		assert parse_text('{"k${escape}": v}')!.root.as_map()['k${text}']!.string() == 'v'
		assert parse_text(doc.to_yaml())!.root.as_map()['k${text}']!.string() == 'v${text}'
		assert parse_text(doc.to_json())!.root.as_map()['k${text}']!.string() == 'v${text}'
		assert json2.decode[map[string]string](doc.to_json())!['k${text}'] == 'v${text}'
	}
	for escape in [r'\U', r'\U0001F60', r'\U0001F60G', r'\U00110000', r'\U80000041', r'\UFFFFFFFF',
		r'\U0000D800', r'\U0000DFFF'] {
		for input in ['a: "${escape}"', 'a: ["${escape}"]', '"${escape}": a'] {
			if _ := parse_text(input) {
				assert false, input
			}
		}
	}
}

fn test_plain_mapping_keys_and_values() ! {
	doc := parse_text('a: &k name\n*k : x\nbla"keks: foo\ntext: b\n  c\nurl: https://example.com')!
	assert doc.value('name').string() == 'x'
	assert doc.root.as_map()['bla"keks']!.string() == 'foo'
	assert doc.value('text').string() == 'b c'
	assert doc.value('url').string() == 'https://example.com'
	assert parse_text('a[bc: safe')!.root.as_map()['a[bc']!.string() == 'safe'
	assert parse_text('- &k name\n- *k : x')!.value('[1].name').string() == 'x'
	for bad in ['- *missing : x', 'a: b: c', '*unknown : x', 'a: &k name\nname: y\n*k : x'] {
		if _ := parse_text(bad) {
			assert false
		}
	}
}

fn test_tab_separated_sequence_entries_and_continuations() ! {
	assert parse_text('-\ta\n-\tb')!.value('[1]').string() == 'b'
	assert parse_text('- - a\n  -\tb')!.to_json() == '[["a","b"]]'
	assert parse_text('- single multiline\n - sequence entry')!.value('[0]').string() == 'single multiline - sequence entry'
}

fn test_flow_mapping_entries_and_separators() ! {
	assert parse_text('[b: c, "a": b, https://example.org,]')!.to_json() == '[{"b":"c"},{"a":"b"},"https://example.org"]'
	assert parse_text('{b, c: d, "q", empty: }')!.to_json() == '{"b":null,"c":"d","q":null,"empty":null}'
	assert parse_text('{ "foo" # comment\n  :bar }')!.value('foo').string() == 'bar'
	assert parse_text('{ &e e: f, k: *e }')!.value('k').string() == 'e'
	for bad in ['[,a]', '[a,,b]', '{b: 1\n c: 2}', 'a: {b: 1\n  c: 2}'] {
		if _ := parse_text(bad) {
			assert false
		}
	}
}

// The exact JSON also checks the number of entries in each mapping.
fn test_colons_in_plain_flow_keys() ! {
	assert parse_text('m: {http://x: 1}')!.to_json() == '{"m":{"http://x":1}}'
	assert parse_text('{a::b: 1}')!.to_json() == '{"a::b":1}'
	assert parse_text('{http://x, y: 1}')!.to_json() == '{"http://x":null,"y":1}'
	assert parse_text('[http://x: 1]')!.to_json() == '[{"http://x":1}]'
	// Without white space or a flow indicator after it, the colon belongs to the key.
	assert parse_text('{a:1}')!.to_json() == '{"a:1":null}'
}

fn test_flow_indicators_after_key_colons() ! {
	assert parse_text('{a:[1,2]}')!.to_json() == '{"a":[1,2]}'
	assert parse_text('{a:{b: 1}}')!.to_json() == '{"a":{"b":1}}'
	assert parse_text('m: {k:[1, 2], j:{z: 1}}')!.to_json() == '{"m":{"k":[1,2],"j":{"z":1}}}'
	assert parse_text('{a: {b:[1]}}')!.to_json() == '{"a":{"b":[1]}}'
	assert parse_text('[a:[1]]')!.to_json() == '[{"a":[1]}]'
	assert parse_text('[a:{b: 1}]')!.to_json() == '[{"a":{"b":1}}]'
	assert parse_text('{a:}')!.to_json() == '{"a":null}'
	assert parse_text('{a:, b: 2}')!.to_json() == '{"a":null,"b":2}'
	assert parse_text('{"a":1}')!.to_json() == '{"a":1}'
	assert parse_text("{'a':1}")!.to_json() == '{"a":1}'
}

fn test_flow_scalar_alias_keys() ! {
	assert parse_text('{a: &k name, *k : x}')!.value('name').string() == 'x'
	for bad in ['{ &k name: 1, *k : 2 }', '{ *missing : 1 }'] {
		if _ := parse_text(bad) {
			assert false
		}
	}
}

fn test_tag_on_document_start_before_collection() ! {
	assert parse_text('--- !\nk: v')!.to_json() == '{"k":"v"}'
	assert parse_text('--- ! # non-specific\n- one')!.to_json() == '["one"]'
	assert parse_text('--- "!"')!.to_json() == '"!"'
	assert parse_text('--- !mytag\nk: v')!.to_json() == '{"k":"v"}'
	assert parse_text('--- !!seq # items\n\n- one\n- two\n...')!.to_json() == '["one","two"]'
	assert parse_text('--- !mytag &root\nk: v')!.value('k').string() == 'v'
	assert parse_text('--- !!map\n&root\nk: v')!.value('k').string() == 'v'
	assert parse_text('--- !!str\n...')!.to_json() == '""'
	if _ := parse_text('--- *missing\nk: v') {
		assert false, 'an alias cannot be skipped as a tag'
	}
}

fn test_yaml_collection_properties() ! {
	assert parse_text('&x\n- a\n- b')!.to_json() == '["a","b"]'
	assert parse_text('k:\n  &x\n  a: b\nother: *x')!.value('other.a').string() == 'b'
	assert parse_text('a: !!str\nb: 1')!.to_json() == '{"a":"","b":1}'
	assert parse_text('a: [!!seq [b, c]]')!.to_json() == '{"a":[["b","c"]]}'
	assert parse_text('{k: !!seq [ a, b ]}')!.to_json() == '{"k":["a","b"]}'
	assert parse_text('[&x !!seq [a], *x]')!.to_json() == '[["a"],["a"]]'
}

fn test_empty_tagged_anchor_and_alias() ! {
	assert parse_text('k:\n  &x !!str\nother: *x')!.to_json() == '{"k":"","other":""}'
}

fn test_explicit_str_tag_keeps_plain_scalar_text() ! {
	doc := parse_text('version: !!str 1.10\nzip: !!str 01234\nanswer: !!str no\n')!
	assert doc.to_json() == '{"version":"1.10","zip":"01234","answer":"no"}'
	assert doc.value('version').string() == '1.10'
	assert parse_text('a: !!str 1e3\nb: !!str null\nc: !!str ~\nd: !!str true\n')!.to_json() == '{"a":"1e3","b":"null","c":"~","d":"true"}'
	assert parse_text('a: [!!str 1.10, !!str 01234]')!.to_json() == '{"a":["1.10","01234"]}'
	assert parse_text('a: {b: !!str 1.10}')!.to_json() == '{"a":{"b":"1.10"}}'
	assert parse_text('- !!str 1.10\n- !!str no')!.to_json() == '["1.10","no"]'
	assert parse_text('--- !!str\n1.10')!.to_json() == '"1.10"'
	assert parse_text('a: !!str\n  1.10')!.to_json() == '{"a":"1.10"}'
	assert parse_text('- !!str\n  1.10')!.to_json() == '["1.10"]'
	assert parse_text('a: !!str 1.10 # c\nb: 1')!.to_json() == '{"a":"1.10","b":1}'
}

fn test_tabs_in_block_scalar_content() ! {
	assert parse_text('a: |2\n  \t\n  y')!.value('a').string() == '\t\ny\n'
	assert parse_text('a: |\n  x\n  \ty')!.value('a').string() == 'x\n\ty\n'
	assert parse_text('a: |\n  \tx\n  y')!.value('a').string() == '\tx\ny\n'
	assert parse_text('a: >2\n  \tx\n  y')!.value('a').string() == '\tx\ny\n'
	if _ := parse_text('a: |2\n \tx') {
		assert false, 'a tab cannot replace required indentation'
	}
}

fn test_parse_anchor_name_with_colon() ! {
	doc := parse_text('&a: key: value\nfoo: *a:')!
	assert doc.to_json() == '{"key":"value","foo":"key"}'
}

fn test_parse_tab_as_separation_in_continuation_line() ! {
	doc := parse_text('foo:\n \tbar')!
	assert doc.to_json() == '{"foo":"bar"}'
	// A leading tab is still rejected as indentation.
	if _ := parse_text('a:\n\tb: 1\n') {
		assert false, 'tab indentation must be rejected'
	} else {
		assert err.msg().contains('tabs are not supported')
	}
}

fn test_parse_set_with_explicit_keys() ! {
	doc := parse_text('--- !!set\n? a\n? b')!
	assert doc.to_json() == '{"a":null,"b":null}'
	// Explicit key followed by an explicit value line.
	explicit := parse_text('? a\n: 1\n')!
	assert explicit.to_json() == '{"a":1}'
}

fn test_anchored_mapping_keys_and_duplicate_explicit_keys() ! {
	assert parse_text('- &k key: *k')!.value('[0].key').string() == 'key'
	assert parse_text('- &k key: value\n- *k')!.value('[1]').string() == 'key'
	assert parse_text('&x a: b\nc: *x')!.to_json() == '{"a":"b","c":"a"}'
	assert parse_text('? &name key\n: *name')!.to_json() == '{"key":"key"}'
	assert parse_text('- first: 1\n  &k second: *k')!.value('[0].second').string() == 'second'
	if _ := parse_text('? a\n: 1\na: 2') {
		assert false
	} else {
		assert err.msg().contains('duplicate mapping key')
	}
}

fn test_sequence_mapping_uses_first_key_column() ! {
	doc := parse_text('items:\n  -   name: x\n      port: 1\n  - name: y\n    port: 2\n')!
	assert doc.value('items[0].name').string() == 'x'
	assert doc.value('items[0].port').int() == 1
	assert doc.value('items[1].port').int() == 2
}
