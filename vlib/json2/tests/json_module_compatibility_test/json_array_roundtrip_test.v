// vtest vflags: -w
import json2

pub struct DocumentFindFilter[T] {
pub:
	selector        ?T
	selector2       ?[]T
	selector3       ?[1]T
	limit           ?int
	skip            ?int
	fields          ?[]string // This breaks the compiler when encoding to JSON
	conflicts       ?bool
	read_quorum     ?int @[json: r]
	update          ?bool
	stable          ?bool
	stale           ?string
	execution_stats ?bool
}

fn test_string() {
	t := DocumentFindFilter[string]{
		selector:  'aa'
		selector2: ['a', 'b']
		selector3: ['z']!
	}

	assert json2.encode(t, escape_unicode: true) == '{"selector":"aa","selector2":["a","b"],"selector3":["z"]}'
	assert json2.decode[DocumentFindFilter[string]]('{"selector":"aa","selector2":["a","b"],"selector3":["z"]}')! == t
}

fn test_int() ! {
	t := DocumentFindFilter[int]{
		selector:  1
		selector2: [1, 2]
		selector3: [3]!
	}

	assert json2.encode(t, escape_unicode: true) == '{"selector":1,"selector2":[1,2],"selector3":[3]}'
	assert json2.decode[DocumentFindFilter[int]]('{"selector":1,"selector2":[1,2],"selector3":[3]}')! == t
}

fn test_none() ! {
	t := DocumentFindFilter[int]{}

	assert json2.encode(t, escape_unicode: true) == '{}'
	assert json2.decode[DocumentFindFilter[int]]('{}')! == t
}

struct F64ArrayPayload {
	arr []f64
}

fn test_encode_decode_struct_with_f64_array_roundtrips() ! {
	original := F64ArrayPayload{
		arr: [0.9716157205240175, 0.9336099585062241]
	}
	encoded := json2.encode(original, escape_unicode: true)
	assert encoded == '{"arr":[0.9716157205240175,0.9336099585062241]}'
	assert json2.decode[F64ArrayPayload](encoded)! == original
}

struct Base {
	options  Options
	profiles Profiles
}

struct Options {
	cfg [6]u8
}

struct Profiles {
	cfg [4][7]u8
}

fn test_main() {
	a := json2.encode(Base{}, escape_unicode: true)
	println(a)
	assert a.contains('"cfg":[[0,0,0,0,0,0,0],[0,0,0,0,0,0,0],[0,0,0,0,0,0,0],[0,0,0,0,0,0,0]]')

	b := json2.decode[Base](a)!
	assert b.options.cfg.len == 6
	assert b.profiles.cfg.len == 4
	assert b.profiles.cfg[0].len == 7
}

struct Wrap[T] {
	val T
}

fn encode[T](value T) string {
	return json2.encode(Wrap[T]{
		val: value
	}, escape_unicode: true)
}

fn test_json_encode_generic_fixed_array_regression() {
	assert encode('x') == '{"val":"x"}'
	assert encode([1, 2]!) == '{"val":[1,2]}'
}

fn test_json_encode_generic_fixed_array_regression_reversed() {
	assert encode([1, 2]!) == '{"val":[1,2]}'
	assert encode('x') == '{"val":"x"}'
}
