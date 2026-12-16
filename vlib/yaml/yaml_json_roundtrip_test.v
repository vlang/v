module yaml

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
