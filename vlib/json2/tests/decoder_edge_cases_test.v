import json2
import time

struct TaggedFields {
	kept   int    @[json: 'renamed']
	hidden int    @[json: '-']
	blank  string @[json: '']
	spaced int    @[json: 'spaced']
}

enum Color {
	red
	green
	blue
}

enum NamedMode {
	fast  @[json: 'quick']
	slow
}

struct OptRuneField {
	r ?rune
}

struct RawOptionText {
	text ?string @[raw]
}

struct RawIntField {
	n int @[raw]
}

struct EmbBase {
	x int
}

struct EmbOuter {
	EmbBase
}

struct EmbTagged {
	EmbBase
	renamed int    @[json: 'other']
	blank   string @[json: '']
}

struct ReqSkipped {
	EmbBase
	gone int @[json: '-'; required]
}

enum MapKey {
	a
	b
}

type OptElements = []?int | string

type TimeArray = []time.Time | string

fn test_struct_tag_rename_skip_empty_and_spaced_attributes() {
	decoded := json2.decode[TaggedFields]('{"renamed":1,"hidden":2,"blank":"b","spaced":3}')!
	assert decoded.kept == 1
	assert decoded.hidden == 0
	assert decoded.blank == 'b'
	assert decoded.spaced == 3
	assert json2.encode(decoded) == '{"renamed":1,"blank":"b","spaced":3}'
}

fn test_enum_values_decode_from_numbers_and_json_aliases() {
	assert json2.decode[Color]('1')! == .green
	assert json2.decode[NamedMode]('"quick"')! == .fast
	assert json2.decode[NamedMode]('"slow"')! == .slow
}

fn test_scientific_numbers_decode_to_integers() {
	cases := {
		'1e3':    i64(1000)
		'+1e3':   i64(1000)
		'1e-3':   i64(0)
		'100e-5': i64(0)
		'1.25e2': i64(125)
		'0e5':    i64(0)
		'-2.5e1': i64(-25)
	}
	for text, expected in cases {
		assert json2.decode[i64]('"${text}"')! == expected, text
	}
	// A plain decimal with a zero fraction keeps its integer part.
	assert json2.decode[i64]('"12.000"')! == 12
	assert json2.decode[i64]('".0"')! == 0
	if _ := json2.decode[i64]('"1e"') {
		assert false, 'a malformed exponent should not decode'
	}
}

fn test_optional_rune_field_null_is_none() {
	assert json2.decode[OptRuneField]('{"r":null}')!.r == none
	assert json2.decode[OptRuneField]('{"r":97}')!.r == ?rune(`a`)
}

fn test_raw_fields_encode_their_text_and_keep_option_values() {
	assert json2.encode(RawOptionText{
		text: '{"a":1}'
	}) == '{"text":{"a":1}}'
	assert json2.encode(RawIntField{7}) == '{"n":7}'
	if _ := json2.decode[RawIntField]('{"n":7}') {
		assert false, '`raw` is only valid on string fields'
	}
}

fn test_array_of_double_pointers_with_null_element() {
	values := json2.decode[[]&&int]('[null,5]')!
	assert values.len == 2
	// The null element leaves the inner pointer nil.
	assert *values[0] == unsafe { nil }
	assert values[1] != unsafe { nil }
	assert **values[1] == 5
}

fn test_map_enum_key_unknown_value_reports_error() {
	json2.decode[map[MapKey]int]('{"a":1,"zzz":2}') or {
		assert err.msg().contains('does not match any field in enum')
		return
	}
	assert false
}

fn test_unknown_keys_are_skipped_in_embedded_structs() {
	decoded := json2.decode[EmbOuter]('{"unknown":{"nested":[1,2]},"x":3}')!
	assert decoded.x == 3
}

fn test_embedded_struct_field_tags_are_applied() {
	decoded := json2.decode[EmbTagged]('{"other":4,"blank":"z","x":1}')!
	assert decoded.renamed == 4
	assert decoded.blank == 'z'
	assert decoded.x == 1
}

fn test_skipped_required_field_is_read_and_discarded() {
	decoded := json2.decode[ReqSkipped]('{"gone":5,"x":1}')!
	assert decoded.gone == 0
	assert decoded.x == 1
	json2.decode[ReqSkipped]('{"x":1}') or {
		assert err.msg().contains('missing required field')
		return
	}
	assert false
}

fn test_option_elements_of_array_variants_accept_null() {
	decoded := json2.decode[OptElements]('[1,null,3]')!
	assert (decoded as []?int).len == 3
}

fn test_time_elements_of_array_variants_read_iso_strings() {
	decoded := json2.decode[TimeArray]('["2022-03-11T13:54:25.000Z"]')!
	times := decoded as []time.Time
	assert times.len == 1
	assert times[0].unix() == 1647006865
}

fn test_doc_to_any_and_reflect() {
	doc := json2.parse_text('42', json2.DecoderOptions{})!
	assert doc.to_any().int() == 42
	assert doc.reflect[int]() == 42

	// A struct cannot be reflected from a non-object document, so it keeps its defaults.
	object_only := json2.parse_text('5', json2.DecoderOptions{})!
	assert object_only.reflect[TaggedFields]() == TaggedFields{}
}

fn test_any_bool_reads_strings() {
	assert json2.Any('false').bool() == false
	assert json2.Any('true').bool() == true
	assert json2.Any('0').bool() == false
	assert json2.Any('0.0').bool() == false
	assert json2.Any('2').bool() == true
	assert json2.Any('').bool() == false
}

fn test_any_as_map_of_strings_handles_arrays_and_scalars() {
	assert json2.Any([1, 2]).as_map_of_strings() == {
		'0': '1'
		'1': '2'
	}
	assert json2.Any(7).as_map_of_strings() == {
		'0': '7'
	}
}

fn test_any_to_time_accepts_time_unix_and_text() {
	stamp := time.unix(1700000000)
	assert json2.Any(stamp).to_time()!.unix() == 1700000000
	assert json2.Any(i64(0)).to_time()!.unix() == 0
	assert json2.Any('1700000000').to_time()!.unix() == 1700000000
	assert json2.Any('2024-01-02T03:04:05Z').to_time()!.unix() == 1704164645
	assert json2.Any('2024-01-02T03:04:05.000Z').to_time()!.unix() == 1704164645
	assert json2.Any('2024-01-02 03:04:05').to_time()!.unix() == 1704164645
	if _ := json2.Any(true).to_time() {
		assert false, 'a bool is not a time'
	}
	// Text that is neither a timestamp nor a known date format is rejected.
	if _ := json2.Any('not a time').to_time() {
		assert false, 'arbitrary text is not a time'
	}
}

fn test_any_to_time_short_string_does_not_panic() {
	// Short strings used to be indexed for the ISO-8601 shape check and panic.
	assert json2.Any('12').to_time()!.unix() == 12
	if _ := json2.Any('ab').to_time() {
		assert false, 'short non-numeric text is not a time'
	}
}

struct NumberHook {
mut:
	value int
}

fn (mut n NumberHook) from_json_number(raw string) ! {
	n.value = raw.int()
}

type NumOrText = NumberHook | string

type NumArray = []NumberHook | string

struct BeastCat {
	cat_name string
}

struct BeastDog {
	dog_name string
}

type Beast = BeastCat | BeastDog

type PrimitiveSum = int | string

fn test_number_decoder_hooks_are_selected_by_sumtypes() {
	single := json2.decode[NumOrText]('42')!
	assert single is NumberHook
	if single is NumberHook {
		assert single.value == 42
	}
	many := json2.decode[NumArray]('[7,8]')!
	assert many is []NumberHook
	if many is []NumberHook {
		assert many.map(it.value) == [7, 8]
	}
}

fn test_sumtype_type_discriminator_errors() {
	// The `_type` value must be a string naming a variant.
	mut wrong_type_kind := false
	json2.decode[Beast]('{"_type":1,"cat_name":"x"}') or {
		assert err.msg().contains('could not resolve sumtype')
		wrong_type_kind = true
	}
	assert wrong_type_kind

	mut unknown_variant := false
	json2.decode[Beast]('{"_type":"Nope","cat_name":"x"}') or {
		assert err.msg().contains('could not resolve sumtype')
		unknown_variant = true
	}
	assert unknown_variant

	// An object cannot be any variant of a primitive-only sum type.
	mut primitive_object := false
	json2.decode[PrimitiveSum]('{"_type":"x"}') or {
		assert err.msg().contains('Invalid json')
		primitive_object = true
	}
	assert primitive_object
}

fn test_checker_error_context_stops_at_a_newline() {
	json2.decode[json2.Any]('{\n"a" 1\n}') or {
		assert err.msg().contains('2:5')
		return
	}
	assert false
}

fn test_decode_error_context_stops_at_a_newline() {
	json2.decode[bool]('"x"\n') or {
		assert err.msg().contains('Invalid json')
		return
	}
	assert false
}
