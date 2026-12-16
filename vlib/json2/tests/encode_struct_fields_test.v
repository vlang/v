import json2

struct PlainStructEncoding {
	name     string @[json: 'display"name']
	optional ?int
	zero     int    @[omitempty]
	hidden   string @[skip]
	ignored  string @[json: '-']
	forced   ?bool  @[required]
}

struct PlainStructEnvelope[T] {
	value T
}

struct PlainStructSibling {
	name string @[json: 'other_name']
}

fn test_plain_struct_encoding_keeps_metadata_and_nested_wrappers() {
	value := PlainStructEncoding{
		name:    'quoted'
		hidden:  'must not appear'
		ignored: 'must not appear either'
		forced:  none
	}
	expected := '{"display\\"name":"quoted","forced":null}'
	assert json2.encode(value) == expected
	assert json2.encode(PlainStructEnvelope[PlainStructEncoding]{ value: value }) == '{"value":${expected}}'
	assert json2.encode(PlainStructEnvelope[PlainStructSibling]{ value: PlainStructSibling{ name: 'sibling' } }) == '{"value":{"other_name":"sibling"}}'
	mut appended := 'prefix:'.bytes()
	json2.encode_append(value, mut appended)
	assert appended.bytestr() == 'prefix:${expected}'
	pretty := json2.encode(value, prettify: true)
	assert pretty == '{\n    "display\\"name": "quoted",\n    "forced": null\n}'
}

struct BuiltinNamedFields {
	i64    i64
	u64    u64
	f32    f32
	f64    f64
	int    int
	i8     i8
	u8     u8
	i16    i16
	bool   bool
	string string
	rest   []string
}

struct SingleBuiltinNamedField {
	i64 i64 @[json: 'number']
}

struct EmbeddedBuiltinNamedFields {
	BuiltinNamedFields
	extra string
}

fn test_encode_fields_named_after_builtin_types() {
	value := BuiltinNamedFields{
		i64:    1
		u64:    2
		f32:    3
		f64:    4
		int:    5
		i8:     6
		u8:     7
		i16:    8
		bool:   true
		string: 'text'
		rest:   ['a']
	}
	expected := '{"i64":1,"u64":2,"f32":3,"f64":4,"int":5,"i8":6,"u8":7,"i16":8,"bool":true,"string":"text","rest":["a"]}'
	assert json2.encode(value) == expected
	assert json2.encode(SingleBuiltinNamedField{ i64: 9 }) == '{"number":9}'
	assert json2.encode(EmbeddedBuiltinNamedFields{
		BuiltinNamedFields: value
		extra:              'z'
	}) == expected[..expected.len - 1] + ',"extra":"z"}'
	$for field in BuiltinNamedFields.fields {
		assert !field.is_embed
	}
}

// The expected strings are the output of `encode_pretty` in the removed cJSON based
// `json` module for the same values.

struct LayoutInner {
	a int
	b []int
}

struct LayoutEmpty {}

struct LayoutOuter {
	name   string
	inner  LayoutInner
	list   []LayoutInner
	empty  LayoutEmpty
	m      map[string]int
	em     map[string]int
	nested [][]int
	objs   map[string]LayoutInner
	strs   []string
	f      f64
}

fn layout_values() LayoutOuter {
	return LayoutOuter{
		name:   'x\ty'
		inner:  LayoutInner{1, [1, 2]}
		list:   [LayoutInner{2, []}, LayoutInner{3, [4]}]
		m:      {
			'k': 1
		}
		nested: [[1, 2], []int{}, [3]]
		objs:   {
			'o': LayoutInner{6, [7]}
		}
		strs:   ['a', 'b']
		f:      1.5
	}
}

fn test_legacy_layout() {
	assert json2.encode(layout_values(), prettify: true, legacy_layout: true) == '{\n\t"name":\t"x\\ty",\n\t"inner":\t{\n\t\t"a":\t1,\n\t\t"b":\t[1, 2]\n\t},\n\t"list":\t[{\n\t\t\t"a":\t2,\n\t\t\t"b":\t[]\n\t\t}, {\n\t\t\t"a":\t3,\n\t\t\t"b":\t[4]\n\t\t}],\n\t"empty":\t{\n\t},\n\t"m":\t{\n\t\t"k":\t1\n\t},\n\t"em":\t{\n\t},\n\t"nested":\t[[1, 2], [], [3]],\n\t"objs":\t{\n\t\t"o":\t{\n\t\t\t"a":\t6,\n\t\t\t"b":\t[7]\n\t\t}\n\t},\n\t"strs":\t["a", "b"],\n\t"f":\t1.5\n}'
	assert json2.encode(LayoutEmpty{}, prettify: true, legacy_layout: true) == '{\n}'
	assert json2.encode([[LayoutInner{}]], prettify: true, legacy_layout: true) == '[[{\n\t\t\t"a":\t0,\n\t\t\t"b":\t[]\n\t\t}]]'
	assert json2.encode([1, 2]!, prettify: true, legacy_layout: true) == '[1, 2]'
}

fn test_legacy_layout_needs_prettify() {
	assert json2.encode(layout_values(), legacy_layout: true) == json2.encode(layout_values())
}

struct JoseHeader {
pub mut:
	cty ?string
	alg string
	typ string = 'JWT'
}

type OptionElem = int | ?int

type OptionName = ?string | int

fn test_encode_omits_absent_optional_string() {
	res := json2.encode(JoseHeader{ alg: 'HS256' })
	assert res == '{"alg":"HS256","typ":"JWT"}'
}

fn test_option_sumtype_variants() {
	empty := ?int(none)
	// Like the removed module, a `none` option variant is written as `{}`.
	assert json2.encode([OptionElem(1), OptionElem(empty), 3]) == '[1,{},3]'
	assert json2.encode([OptionElem(1), OptionElem(?int(5)), 3]) == '[1,5,3]'
	no_name := ?string(none)
	assert json2.encode(OptionName(no_name)) == '{}'
	assert json2.encode(OptionName(?string('x"y'))) == '"x\\"y"'
}

fn test_option_values_outside_struct_fields() {
	none_int := ?int(none)
	assert json2.encode(none_int) == 'null'
	assert json2.encode(?int(7)) == '7'
	assert json2.encode([?int(1), none, 3]) == '[1,null,3]'
	assert json2.encode({
		'a': ?int(1)
		'b': none
	}) == '{"a":1,"b":null}'
}

struct Disk {
	dev  string
	size ?struct {
		value u64
	}
}

fn test_encode_present_anonymous_struct() {
	disk := Disk{
		size: struct {
			value: 123
		}
	}
	disk_str := json2.encode[Disk](disk)
	assert disk_str == '{"dev":"","size":{"value":123}}'
}

fn test_encode_absent_anonymous_struct() {
	disk := Disk{}
	disk_str := json2.encode[Disk](disk)
	assert disk_str == '{"dev":""}'
}

type Enabled = bool

struct BooleanOptions {
	plain          bool
	enabled        bool     @[json: 'isEnabled'; omitempty]
	aliased        Enabled  @[omitempty]
	optional       ?bool    @[omitempty]
	optional_alias ?Enabled @[omitempty]
}

struct EmbeddedBooleanOptions {
	BooleanOptions
	name string
}

fn test_omitempty_false_boolean_fields() {
	assert json2.encode(BooleanOptions{}) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional: false }) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional_alias: Enabled(false) }) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional_alias: Enabled(true) }) == '{"plain":false,"optional_alias":true}'
	assert json2.encode(BooleanOptions{
		enabled:  true
		aliased:  Enabled(true)
		optional: true
	}) == '{"plain":false,"isEnabled":true,"aliased":true,"optional":true}'
}

fn test_omitempty_false_booleans_in_embedded_structs() {
	assert json2.encode(EmbeddedBooleanOptions{
		BooleanOptions: BooleanOptions{ optional: false }
		name:           'example'
	}) == '{"plain":false,"name":"example"}'
}
