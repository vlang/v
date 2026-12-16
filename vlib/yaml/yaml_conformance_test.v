module yaml

// Conformance-style coverage. Each case mirrors a pattern from the YAML 1.2
// spec (or the public yaml-test-suite) that's within the subset V's parser
// implements: plain mappings, sequences, scalars, flow style, JSON-superset
// documents. Anchors, aliases, tags, merge keys, multi-document streams and
// the chomp/indent indicators on block scalars are intentionally NOT covered:
// V's parser does not support them today.
//
// Each case is `name | yaml_input | expected_json` and is verified by parsing
// `yaml_input`, serializing to JSON, and comparing against the expected JSON
// via `json_logically_eq` (see `test_helpers.v`).
//
// Scalar variants (booleans, nulls, numeric underscores), quoted-string
// escapes, block scalars, `[]`/`{}`, and the empty document are exercised by
// `yaml_edge_cases_test.v` with stricter, typed assertions; not duplicated here.

struct ConformanceCase {
	name     string
	src      string
	expected string
}

const cases = [
	ConformanceCase{
		name:     'single scalar mapping'
		src:      'key: value'
		expected: '{"key":"value"}'
	},
	ConformanceCase{
		name:     'integer values'
		src:      'a: 1\nb: -2\nc: 0\nd: 9223372036854775807'
		expected: '{"a":1,"b":-2,"c":0,"d":9223372036854775807}'
	},
	ConformanceCase{
		name:     'float values'
		src:      'a: 1.5\nb: -0.001\nc: 1.0e10\nd: -1.5e-3'
		expected: '{"a":1.5,"b":-0.001,"c":10000000000,"d":-0.0015}'
	},
	ConformanceCase{
		name:     'simple sequence'
		src:      'items:\n  - one\n  - two\n  - three'
		expected: '{"items":["one","two","three"]}'
	},
	ConformanceCase{
		name:     'nested mapping under sequence item'
		src:      'servers:\n  - host: a\n    port: 1\n  - host: b\n    port: 2'
		expected: '{"servers":[{"host":"a","port":1},{"host":"b","port":2}]}'
	},
	ConformanceCase{
		name:     'flow sequence inline'
		src:      'tags: [web, api, db]'
		expected: '{"tags":["web","api","db"]}'
	},
	ConformanceCase{
		name:     'flow mapping inline'
		src:      'config: {host: a, port: 8080}'
		expected: '{"config":{"host":"a","port":8080}}'
	},
	ConformanceCase{
		name:     'mixed flow and block'
		src:      'top:\n  inner:\n    - {k: v, n: 1}\n    - [a, b, c]'
		expected: '{"top":{"inner":[{"k":"v","n":1},["a","b","c"]]}}'
	},
	ConformanceCase{
		name:     'deeply nested mapping'
		src:      'a:\n  b:\n    c:\n      d:\n        e: end'
		expected: '{"a":{"b":{"c":{"d":{"e":"end"}}}}}'
	},
	ConformanceCase{
		name:     'sequence of sequences'
		src:      'matrix:\n  - [1, 2, 3]\n  - [4, 5, 6]\n  - [7, 8, 9]'
		expected: '{"matrix":[[1,2,3],[4,5,6],[7,8,9]]}'
	},
	ConformanceCase{
		name:     'unicode in string values'
		src:      'a: "café"\nb: "日本語"\nc: plain café'
		expected: '{"a":"café","b":"日本語","c":"plain café"}'
	},
	ConformanceCase{
		name:     'comment is stripped'
		src:      '# leading comment\nkey: value # trailing comment'
		expected: '{"key":"value"}'
	},
	ConformanceCase{
		name:     'document separator markers are tolerated'
		src:      '---\na: 1\n...'
		expected: '{"a":1}'
	},
	ConformanceCase{
		name:     'JSON-superset input (object)'
		src:      '{"a": 1, "b": [2, 3]}'
		expected: '{"a":1,"b":[2,3]}'
	},
	ConformanceCase{
		name:     'JSON-superset input (array root)'
		src:      '[1, 2, {"three": 3}]'
		expected: '[1,2,{"three":3}]'
	},
	ConformanceCase{
		name:     'sequence containing null'
		src:      'a:\n  - one\n  - ~\n  - three'
		expected: '{"a":["one",null,"three"]}'
	},
	ConformanceCase{
		name:     'mapping with quoted keys containing dots'
		src:      'plain: 1\n"a.b": 2\n"c.d.e": 3'
		expected: '{"plain":1,"a.b":2,"c.d.e":3}'
	},
	ConformanceCase{
		name:     'mixed types in flow sequence'
		src:      'mix: [1, "two", true, null, 3.14]'
		expected: '{"mix":[1,"two",true,null,3.14]}'
	},
	ConformanceCase{
		name:     'nested flow inside block sequence'
		src:      'items:\n  - {a: 1, b: [x, y]}\n  - {a: 2, b: [z]}'
		expected: '{"items":[{"a":1,"b":["x","y"]},{"a":2,"b":["z"]}]}'
	},
]!

fn test_yaml_conformance_cases() ! {
	mut failed := []string{}
	for c in cases {
		doc := parse_text(c.src) or {
			failed << '${c.name}: parse error: ${err}'
			continue
		}
		got := doc.to_json()
		matched := json_logically_eq(got, c.expected) or {
			failed << '${c.name}: invalid JSON produced: ${got} (vs expected ${c.expected}): ${err}'
			continue
		}
		if !matched {
			failed << '${c.name}: got ${got}, want ${c.expected}'
		}
	}
	if failed.len > 0 {
		eprintln('YAML conformance failures (${failed.len}/${cases.len}):')
		for f in failed {
			eprintln('  - ${f}')
		}
		assert false, '${failed.len} conformance case(s) failed'
	}
}

// JSON round-trip: parse_text() should accept any JSON document (YAML 1.2 is
// a JSON superset), and to_json() should produce a JSON document that
// re-parses to the same logical tree. This guards against regressions in
// either the parser's JSON-superset fast path or the serializer's escaping.

const json_corpus = [
	// scalars
	'true',
	'false',
	'null',
	'0',
	'-1',
	'1234567890',
	'3.14159',
	'1.5e-10',
	'""',
	'"hello"',
	'"with\\"quote"',
	'"with\\nnewline"',
	'"unicode: \\u00e9 \\u4e2d"',
	'"verbatim utf8: café 中"',
	// arrays
	'[]',
	'[1]',
	'[1,2,3]',
	'["a","b","c"]',
	'[null,true,false,1,1.5,"s"]',
	'[[1,2],[3,4],[]]',
	'[{"k":"v"},{"k":"w"}]',
	// objects
	'{}',
	'{"a":1}',
	'{"a":1,"b":2,"c":3}',
	'{"nested":{"deep":{"deeper":42}}}',
	'{"mixed":[1,{"k":"v"},null,true]}',
	'{"empty_arr":[],"empty_obj":{}}',
	'{"unicode_key_café":"value","quoted.key":"v2"}',
	// edge sizes
	'[0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19]',
	'{"a":1,"b":2,"c":3,"d":4,"e":5,"f":6,"g":7,"h":8,"i":9,"j":10}',
]!

fn test_json_corpus_roundtrip() ! {
	mut failed := []string{}
	for input in json_corpus {
		doc := parse_text(input) or {
			failed << 'parse error on ${input}: ${err}'
			continue
		}
		out := doc.to_json()
		eq := json_logically_eq(input, out) or {
			failed << '${input} -> ${out}: invalid JSON produced (${err})'
			continue
		}
		if !eq {
			failed << '${input} -> ${out}: not logically equal'
		}
	}
	if failed.len > 0 {
		eprintln('JSON round-trip failures (${failed.len}/${json_corpus.len}):')
		for f in failed {
			eprintln('  - ${f}')
		}
		assert false, '${failed.len} round-trip case(s) failed'
	}
}

// Anti-regression for the "first call works, repeated call breaks" family
// that used to surface in the json2.Any rebuild path: parse + to_json must
// be byte-stable across iterations on the same input. 500 iterations are
// enough to flush the original failure mode without bloating CI runtime.
fn test_json_roundtrip_is_idempotent_under_repetition() ! {
	src := '{"users":[{"id":1,"name":"alice","tags":["x","y"]},{"id":2,"name":"bob","tags":[]}],"meta":{"count":2,"page":null,"flags":{"a":true,"b":false}}}'
	mut prev := parse_text(src)!.to_json()
	for _ in 0 .. 500 {
		curr := parse_text(prev)!.to_json()
		assert curr == prev, 'round-trip drift detected'
		prev = curr
	}
}

struct EscapedUnicode {}

pub fn (value EscapedUnicode) to_json() string {
	return r'"\uD83D\uDE00"'
}

struct RootEscape {
	s string
}

pub fn (value RootEscape) to_json() string {
	return r'{"s": "\uD83D\uDE00"}'
}

// json2.encode appends a custom `to_json()` result verbatim, so a valid JSON
// escape reaches the YAML parser. A surrogate pair is one character and has to
// survive the round trip.
fn test_surrogate_pair_from_custom_encoder() ! {
	assert encode[EscapedUnicode](EscapedUnicode{}) == '"😀"'
}

fn test_surrogate_pair_in_nested_values() ! {
	encoded := encode[RootEscape](RootEscape{})
	assert encoded.contains('😀')
	assert decode[string](r'"\uD83D\uDE00"')! == '😀'
	// The first and the last supplementary code points.
	assert decode[string](r'"\uD83C\uDFFF"')! == rune(0x1f3ff).str()
	assert decode[string](r'"\uDBFF\uDFFF"')! == rune(0x10ffff).str()
}

fn test_surrogate_pair_as_mapping_key() ! {
	doc := parse_text(r'"\uD83D\uDE00": value')!
	assert doc.value('😀').string() == 'value'
}

fn test_escapes_outside_the_surrogate_ranges_still_work() ! {
	assert decode[string](r'"A"')! == 'A'
	assert decode[string](r'"\n\t"')! == '\n\t'
	assert decode[string](r'"\u00e9"')! == 'é'
	// The edges of the BMP ranges around the surrogate block.
	assert decode[string](r'"\uD7FF"')! == rune(0xd7ff).str()
	assert decode[string](r'"\uE000"')! == rune(0xe000).str()
}

fn test_escaped_backslash_u_stays_text() ! {
	// `\\` resolves first, so the `u` that follows is an ordinary character.
	assert decode[string](r'"a\\u0041"')! == 'a\\u0041'
}

fn test_unpaired_surrogates_are_rejected() ! {
	// A high surrogate with no following escape.
	if _ := decode[string](r'"\uD83D"') {
		assert false, 'lone high surrogate must not decode'
	}
	// A high surrogate followed by an escape that is not a low surrogate.
	if _ := decode[string](r'"\uD83D\u0041"') {
		assert false, 'high surrogate followed by a non-surrogate must not decode'
	}
	// A low surrogate on its own.
	if _ := decode[string](r'"\uDE00"') {
		assert false, 'lone low surrogate must not decode'
	}
	// A truncated pair at the end of the string.
	if _ := decode[string](r'"\uD83D\uD8"') {
		assert false, 'truncated pair must not decode'
	}
}
