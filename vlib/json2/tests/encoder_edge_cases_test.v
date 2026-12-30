import json2

enum SmallUnsigned as u8 {
	a = 200
}

struct OmitF64 {
	value ?f64 @[omitempty]
}

struct RawOptionText {
	text ?string @[raw]
}

struct RawIntField {
	n int @[raw]
}

struct SumItem {
	a int
}

type Item = SumItem | []SumItem | []int

type FixedItems = [2]SumItem | int

struct FixedHolder {
	f FixedItems
}

fn test_narrow_unsigned_enum_encodes_its_number() {
	assert json2.encode(SmallUnsigned.a, enum_as_int: true) == '200'
}

fn test_invalid_utf8_encodes_as_replacement_characters() {
	// An overlong 3-byte sequence and an out-of-range 4-byte sequence are not
	// valid UTF-8, so each byte is replaced one at a time.
	overlong := [u8(0xe0), 0x80, 0x80].bytestr()
	assert json2.encode(overlong, escape_unicode: true) == r'"\ufffd\ufffd\ufffd"'
	too_high := [u8(0xf4), 0x90, 0x80, 0x80].bytestr()
	assert json2.encode(too_high, escape_unicode: true) == r'"\ufffd\ufffd\ufffd\ufffd"'
	// A broken continuation after a would-be surrogate lead keeps the bytes apart.
	broken_surrogate := [u8(0xed), 0xa0, 0x41].bytestr()
	assert json2.encode(broken_surrogate, escape_unicode: true) == r'"\ufffd\ufffdA"'
}

fn test_fixed_array_sumtype_variant_layouts() {
	value := FixedHolder{
		f: FixedItems([SumItem{1}, SumItem{2}]!)
	}
	assert json2.encode(value) == '{"f":[{"a":1,"_type":"SumItem"},{"a":2,"_type":"SumItem"}]}'
	assert json2.encode(value, prettify: true, legacy_layout: true) == '{
	"f":	[{
			"a":	1,
			"_type":	"SumItem"
		}, {
			"a":	2,
			"_type":	"SumItem"
		}]
}'
}

fn test_sumtype_array_elements_encode_by_their_own_kind() {
	structs := Item([SumItem{1}, SumItem{2}])
	assert json2.encode(structs) == '[{"a":1,"_type":"SumItem"},{"a":2,"_type":"SumItem"}]'
	numbers := Item([1, 2])
	assert json2.encode(numbers) == '[1,2]'
}

fn test_omitempty_option_float_zero_is_omitted() {
	assert json2.encode(OmitF64{}) == '{}'
	assert json2.encode(OmitF64{
		value: 0.0
	}) == '{}'
	assert json2.encode(OmitF64{
		value: 1.5
	}) == '{"value":1.5}'
}

fn test_raw_fields_encode_their_text_verbatim() {
	assert json2.encode(RawOptionText{
		text: '{"a":1}'
	}) == '{"text":{"a":1}}'
	// `@[raw]` on a non-string field has no text to write, so the value is encoded.
	assert json2.encode(RawIntField{7}) == '{"n":7}'
}

fn test_json5_empty_map_key_stays_quoted() {
	assert json2.encode({
		'': 1
	}, json5: true, unquoted_keys: true) == '{"":1}'
}

struct EmbedUser {
	id int
}

struct EmbedGroup {
	id int
}

struct EmbedMember {
	EmbedUser
	EmbedGroup
}

fn test_embedded_structs_with_same_field_name_encode_unique_keys() {
	encoded := json2.encode(EmbedMember{
		EmbedUser:  EmbedUser{ id: 1 }
		EmbedGroup: EmbedGroup{ id: 2 }
	})
	assert encoded == '{"id":1,"EmbedGroup.id":2}'
	// The plain and prefixed keys both decode back to their own embed.
	decoded := json2.decode[EmbedMember](encoded, json2.DecoderOptions{})!
	assert decoded.EmbedUser.id == 1
	assert decoded.EmbedGroup.id == 2
}

struct CustomJsonPoint {
	x int
	y int
}

fn (p CustomJsonPoint) to_json() string {
	return '"${p.x},${p.y}"'
}

struct CustomJsonPair {
	a int
}

fn (p CustomJsonPair) json_str() string {
	return '"pair:${p.a}"'
}

type CustomJsonShape = CustomJsonPoint | int

type CustomJsonOptionalShape = ?CustomJsonPoint | int

type CustomJsonEncodableShape = CustomJsonPair | int

fn test_sumtype_struct_variant_uses_to_json() {
	assert json2.encode(CustomJsonPoint{1, 2}) == '"1,2"'
	assert json2.encode(CustomJsonShape(CustomJsonPoint{1, 2})) == '"1,2"'
	assert json2.encode(CustomJsonShape(7)) == '7'
	assert json2.encode([CustomJsonShape(CustomJsonPoint{3, 4})]) == '["3,4"]'
	// A set option payload is written like the variant it holds.
	assert json2.encode(CustomJsonOptionalShape(?CustomJsonPoint{1, 2})) == '"1,2"'
	// `Encodable` (`json_str`) is honored for a struct variant too.
	assert json2.encode(CustomJsonEncodableShape(CustomJsonPair{5})) == '"pair:5"'
}
