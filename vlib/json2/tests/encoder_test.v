import json2 as json
import time

struct StructType[T] {
mut:
	val T
}

fn test_json_string_characters() {
	assert json.encode([u8(`/`)].bytestr()).bytes() == r'"/"'.bytes()
	assert json.encode([u8(`\\`)].bytestr()).bytes() == r'"\\"'.bytes()
	assert json.encode([u8(`"`)].bytestr()).bytes() == r'"\""'.bytes()
	assert json.encode([u8(`\n`)].bytestr()).bytes() == r'"\n"'.bytes()
	assert json.encode(r'\n\r') == r'"\\n\\r"'
	assert json.encode('\\n') == r'"\\n"'
	assert json.encode(r'\n\r\b') == r'"\\n\\r\\b"'
	assert json.encode(r'\"/').bytes() == r'"\\\"/"'.bytes()

	assert json.encode(r'\n\r\b\f\t\\\"\/') == r'"\\n\\r\\b\\f\\t\\\\\\\"\\/"'

	text := json.decode[json.Any](r'"\n\r\b\f\t\\\"\/"') or { '' }
	assert text.json_str() == '"\\n\\r\\b\\f\\t\\\\\\"/"'

	assert json.encode("fn main(){nprintln('Hello World! Helo \$a')\n}") == '"fn main(){nprintln(\'Hello World! Helo \$a\')\\n}"'
	assert json.encode(' And when "\'s are in the string, along with # "') == '" And when \\"\'s are in the string, along with # \\""'
	assert json.encode('a \\\nb') == r'"a \\\nb"'
	assert json.encode('Name\tJosé\nLocation\tSF.') == '"Name\\tJosé\\nLocation\\tSF."'
}

fn test_json_escape_low_chars() {
	esc := '\u001b'
	assert esc.len == 1
	text := json.Any(esc)
	assert text.json_str() == r'"\u001b"'

	assert json.encode('\u000f') == r'"\u000f"'
	assert json.encode('\u0020') == r'" "'
	assert json.encode('\u0000') == r'"\u0000"'
}

fn test_json_string() {
	text := json.Any('te✔st')

	assert text.json_str() == r'"te✔st"'
	assert json.encode('te✔st', escape_unicode: true) == r'"te\u2714st"'

	boolean := json.Any(true)
	assert boolean.json_str() == 'true'
	integer := json.Any(int(-5))
	assert integer.json_str() == '-5'
	u64integer := json.Any(u64(5000))
	assert u64integer.json_str() == '5000'
	i64integer := json.Any(i64(-17))
	assert i64integer.json_str() == '-17'
}

fn test_json_string_emoji() {
	text := json.Any('🐈')
	assert text.json_str() == r'"🐈"'
	assert json.Any('💀').json_str() == r'"💀"'

	assert json.encode('🐈') == r'"🐈"'
	assert json.encode('💀') == r'"💀"'
	// assert json.encode('🐈💀') == r'"🐈💀"'
}

fn test_json_string_non_ascii() {
	text := json.Any('ひらがな')
	assert text.json_str() == r'"ひらがな"'

	assert json.encode('ひらがな', escape_unicode: true) == r'"\u3072\u3089\u304c\u306a"'
}

fn test_utf8_strings_are_not_modified() {
	original := '{"s":"Schilddrüsenerkrankungen"}'
	deresult := json.decode[json.Any](original)!
	assert deresult.str() == original

	assert json.encode('ü') == '"ü"'
	assert json.encode('Schilddrüsenerkrankungen') == '"Schilddrüsenerkrankungen"'
}

fn test_encoder_unescaped_utf32() ! {
	jap_text := json.Any('ひらがな')

	assert json.encode(jap_text) == '"${jap_text}"'

	emoji_text := json.Any('🐈')
	assert json.encode(emoji_text) == '"${emoji_text}"'

	assert json.encode('ひらがな') == '"ひらがな"'
}

fn test_encoder_prettify() {
	obj := {
		'hello': json.Any('world')
		'arr':   [json.Any('im a string'), [json.Any('3rd level')]]
		'obj':   {
			'map': json.Any('map inside a map')
		}
	}
	assert json.encode(obj, prettify: true, indent_string: '  ') == '{
  "arr": [
    "im a string",
    [
      "3rd level"
    ]
  ],
  "hello": "world",
  "obj": {
    "map": "map inside a map"
  }
}'
}

pub struct Test {
	val string
}

struct SharedMapHolder {
	a     int
	cache shared map[u64]string
}

fn test_encode_struct_with_string_field() {
	enc := json.encode(Test{'hello!'})
	assert enc == '{"val":"hello!"}'
}

fn test_encode_struct_with_shared_map_field() {
	mut holder := SharedMapHolder{
		a: 1
	}

	rlock holder.cache {
		assert json.encode(holder) == '{"a":1,"cache":{}}'
	}
}

pub struct Uri {
	protocol string
	path     string
}

pub fn (u Uri) json_str() string {
	return '"${u.protocol}://${u.path}"'
}

fn test_encode_encodable() {
	assert json.encode(Uri{'file', 'path/to/file'}) == '"file://path/to/file"'
}

fn test_encode_array() {
	array_of_struct := [StructType[[]bool]{
		val: [false, true]
	}, StructType[[]bool]{
		val: [true, false]
	}]

	assert json.encode([1, 2, 3]) == '[1,2,3]'

	assert json.encode(array_of_struct) == '[{"val":[false,true]},{"val":[true,false]}]'
}

fn test_encode_simple() {
	assert json.encode('hello!') == '"hello!"'
	assert json.encode(1) == '1'
}

fn test_encode_value() {
	mut manifest := map[string]json.Any{}

	manifest['server_path'] = json.Any('new_path')
	manifest['last_updated'] = json.Any('timestamp.format_ss()')
	manifest['from_source'] = json.Any('from_source')

	assert json.encode(manifest, prettify: true, indent_string: '  ') == r'{
  "from_source": "from_source",
  "last_updated": "timestamp.format_ss()",
  "server_path": "new_path"
}'
}

fn test_encode_time() {
	assert json.encode({
		'bro': json.Any(time.Time{})
	}) == '{"bro":"0000-01-01T00:00:00.000Z"}'

	assert json.encode({
		'bro': time.Time{}
	}) == '{"bro":"0000-01-01T00:00:00.000Z"}'

	assert json.encode(time.Time{}) == '"0000-01-01T00:00:00.000Z"'
}

fn test_encode_float() {
	// remove ending `.0`
	assert json.encode(1.0) == '1'

	// Floats in [1e-6, 1e21) use decimal notation, like Go's encoding/json.
	assert json.encode(1.0e+10) == '10000000000'
	assert json.encode(1.0e10) == '10000000000'
	assert json.encode(1.e10) == '10000000000'
	assert json.encode(1.0e-10) == '1e-10'
	assert json.encode(1.1e10) == '11000000000'
}

struct PrettifyEmptyCollectionsFixture {
	empty_list []int
	empty_map  map[string]int
	plain      int
}

fn test_encoder_prettify_empty_collections() {
	// An empty collection used to raise the indentation level when it was opened, but
	// the matching lowering lived in the loop body that an empty collection never
	// enters. The leaked level pushed every later member one level too deep, and one
	// level deeper again for each further empty collection, so the indentation grew
	// with the position in the document instead of with the nesting.
	fixture := PrettifyEmptyCollectionsFixture{
		empty_list: []
		empty_map:  {}
		plain:      1
	}
	assert json.encode(fixture, prettify: true, indent_string: '  ') == '{
  "empty_list": [],
  "empty_map": {},
  "plain": 1
}'
}

struct Baz {
	c bool = true
}

struct Foo {
	Baz
	a int = 1
	b int = 2
}

struct Bar {
	Foo
	a string = '1'
	c string = '3'
}

struct Environment {
	vflags string
}

struct HistoryEvent {
	Environment
}

struct History {
pub mut:
	history_events []HistoryEvent
}

struct Classifier {
	History
}

struct RoundtripInner {
	inner []f64
}

struct RoundtripOuter {
	RoundtripInner
	test f64
}

struct Article {
	title       string
	description string
}

struct ArticlePlus {
	Article
	perex string
}

fn test_embed() {
	assert json.encode(Bar{}) == '{"Foo.Baz.c":true,"Foo.a":1,"b":2,"a":"1","c":"3"}'
	assert json.encode(Bar{}, prettify: true) == '{
    "Foo.Baz.c": true,
    "Foo.a": 1,
    "b": 2,
    "a": "1",
    "c": "3"
}'
}

fn test_decode_embed_with_prefixed_keys() {
	decoded := json.decode[Bar]('{"a":"1","c":"3","Foo.a":4,"b":2,"Foo.Baz.c":false}')!
	assert decoded.a == '1'
	assert decoded.c == '3'
	assert decoded.Foo.a == 4
	assert decoded.Foo.b == 2
	assert decoded.Foo.Baz.c == false
}

fn test_decode_embed_roundtrip_with_flattened_keys() {
	mut classifier := Classifier{}
	classifier.history_events = [
		HistoryEvent{
			Environment: Environment{
				vflags: 'one'
			}
		},
		HistoryEvent{
			Environment: Environment{
				vflags: 'two'
			}
		},
	]
	encoded := json.encode(classifier)
	assert encoded == '{"history_events":[{"vflags":"one"},{"vflags":"two"}]}'
	decoded := json.decode[Classifier](encoded)!
	assert decoded.history_events.len == 2
	assert decoded.history_events[0].Environment.vflags == 'one'
	assert decoded.history_events[1].Environment.vflags == 'two'
}

fn test_decode_embed_with_nested_objects() {
	decoded :=
		json.decode[Classifier]('{"History":{"history_events":[{"Environment":{"vflags":"legacy"}}]}}')!
	assert decoded.history_events.len == 1
	assert decoded.history_events[0].Environment.vflags == 'legacy'
}

fn test_embed_roundtrip_preserves_declaration_order() {
	str := '{"inner":[1,2,3,4,5],"test":1.2}'
	data := json.decode[RoundtripOuter](str)!
	assert json.encode(data) == str
}

fn test_encode_array_of_embedded_structs_preserves_declaration_order() {
	list_of_object := [
		ArticlePlus{
			title:       'One good title'
			description: 'this is the first'
		},
		ArticlePlus{
			title:       'Other good title'
			description: 'more one'
		},
		ArticlePlus{
			title:       'Other good title'
			description: 'more one'
			perex:       'good perex'
		},
	]
	assert json.encode(list_of_object) == '[{"title":"One good title","description":"this is the first","perex":""},{"title":"Other good title","description":"more one","perex":""},{"title":"Other good title","description":"more one","perex":"good perex"}]'
}

struct StructTypeSkippedFields[T] {
mut:
	val  T @[json: '-']
	val1 T
	val2 T @[json: '-']
	val3 T
}

struct StructTypeSkippedFields1[T] {
mut:
	val  T
	val1 T @[json: '-']
	val2 T
	val3 T @[json: '-']
}

struct StructTypeSkippedFields2[T] {
mut:
	val  T @[json: '-']
	val1 T @[json: '-']
	val2 T @[json: '-']
	val3 T @[json: '-']
}

struct StructTypeSkippedFields3[T, U, V] {
mut:
	val  T @[json: '-']
	val1 U
	val2 V
	val3 T @[json: '-']
}

struct StructTypeSkippedFields4 {
mut:
	val  string @[json: '-']
	val1 i64
	val2 f64
	val3 time.Time
}

struct StructTypeSkippedFields5 {
mut:
	val  string @[json: '-']
	val1 i64    @[json: '-']
	val2 f64
	val3 time.Time
}

struct StructTypeSkippedFields6 {
mut:
	val  string @[json: '-']
	val1 i64
	val2 f64 @[json: '-']
	val3 time.Time
}

struct StructTypeSkippedFields7 {
mut:
	val  string
	val1 i64 @[json: '-']
	val2 f64 @[json: '-']
	val3 time.Time
}

struct StructTypeSkippedFields8 {
mut:
	val  string
	val1 i64 @[json: '-']
	val2 f64
	val3 time.Time @[json: '-']
}

struct StructTypeSkippedFields9 {
mut:
	val  string
	val1 i64 @[skip]
	val2 f64
	val3 time.Time @[skip]
}

fn test_encode_struct_skipped_fields() {
	assert json.encode(StructTypeSkippedFields[string]{
		val:  'string_val'
		val1: 'string_val1'
		val2: 'string_val2'
		val3: 'string_val3'
	}) == '{"val1":"string_val1","val3":"string_val3"}'

	assert json.encode(StructTypeSkippedFields1[string]{
		val:  'string_val'
		val1: 'string_val1'
		val2: 'string_val2'
		val3: 'string_val3'
	}) == '{"val":"string_val","val2":"string_val2"}'

	assert json.encode(StructTypeSkippedFields2[string]{
		val:  'string_val'
		val1: 'string_val1'
		val2: 'string_val2'
		val3: 'string_val3'
	}) == '{}'

	assert json.encode(StructTypeSkippedFields3[string, i64, f64]{
		val:  'string_val'
		val1: 1
		val2: 1.0
		val3: 'string_val'
	}) == '{"val1":1,"val2":1}'

	assert json.encode(StructTypeSkippedFields4{
		val:  'string_val'
		val1: 1
		val2: 1.0
	}) == '{"val1":1,"val2":1,"val3":"0000-01-01T00:00:00.000Z"}'

	assert json.encode(StructTypeSkippedFields5{
		val:  'string_val'
		val1: 1
		val2: 1.0
	}) == '{"val2":1,"val3":"0000-01-01T00:00:00.000Z"}'

	assert json.encode(StructTypeSkippedFields6{
		val:  'string_val'
		val1: 1
		val2: 1.0
	}) == '{"val1":1,"val3":"0000-01-01T00:00:00.000Z"}'

	assert json.encode(StructTypeSkippedFields7{
		val:  'string_val'
		val1: 1
		val2: 1.0
	}) == '{"val":"string_val","val3":"0000-01-01T00:00:00.000Z"}'

	assert json.encode(StructTypeSkippedFields8{
		val:  'string_val'
		val1: 1
		val2: 1.0
	}) == '{"val":"string_val","val2":1}'

	assert json.encode(StructTypeSkippedFields9{
		val:  'string_val'
		val1: 1
		val2: 1.0
	}) == '{"val":"string_val","val2":1}'
}
