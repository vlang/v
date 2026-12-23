import json2 as json
import time
import math
import math.big

type StrAlias = string
type BoolAlias = bool
type IntAlias = int
type FloatAlias = f64

// Keep non-JSON metadata valid while testing that the encoder ignores it.
@[attribute]
struct Badattr {
	value string
}

@[attribute]
struct Foobar {}

enum TestEnum {
	a
	b  @[json: 'BBB']
	c = 10
	d  @[Badattr: 'bad'; Foobar]
}

type EnumAlias = TestEnum

@[json_as_number]
enum NumberedTestEnum {
	a
	b = 5
}

type Sum = int | string
type SumAlias = Sum

struct Basic {
	a int
	b string
	c bool
}

struct NumberedEnumWrap {
	a NumberedTestEnum
}

type BasicAlias = Basic

struct Opt {
	a ?int
}

type OptAlias = Opt

struct OptRequiered {
	a ?int @[required]
}

type OptRequieredAlias = OptRequiered

struct CustomString {
	data string
}

pub fn (cs CustomString) to_json() string {
	return '"<<<' + cs.data + '>>>"'
}

type CustomStringAlias = CustomString

type NullAlias = json.Null

type TimeAlias = time.Time

type BigAlias = big.Integer

struct NamedFields {
	a    int    @[json: 'id']
	name string @[json: 'Name']
}

type NamedFieldsAlias = NamedFields

struct SkipFields {
	a    int    @[json: '-']
	name string @[skip]
}

type SkipFieldsAlias = SkipFields

struct SkipSomeFields {
	a    int    @[json: '-']
	name string @[skip]
	hi   bool = true
}

type SkipSomeFieldsAlias = SkipSomeFields

struct PointerFields {
	next &PointerFields = unsafe { nil }
	data int
}

type PointerFieldsAlias = PointerFields

struct F64ArrayRoundtripPayload {
	arr []f64
}

struct OmitFields {
	a ?bool         @[omitempty]
	b string        @[omitempty]
	c int           @[omitempty]
	d f64           @[omitempty]
	e ?string = ''  @[omitempty]
	f ?int    = 0   @[omitempty]
	g ?f64    = 0.0 @[omitempty]
}

type OmitFieldsAlias = OmitFields

struct OmitemptyRegressionNumber {
	min int
	max int
}

struct OmitemptyRegressionResp {
	options  []string          @[omitempty]
	metadata map[string]string @[omitempty]
	number   &OmitemptyRegressionNumber = unsafe { nil } @[omitempty]
	config   ?OmitemptyRegressionNumber                  @[omitempty]
}

fn test_primitives() {
	assert json.encode('hello') == '"hello"'
	assert json.encode(StrAlias('hello')) == '"hello"'
	assert json.encode(true) == 'true'
	assert json.encode(BoolAlias(false)) == 'false'
	assert json.encode(-12345) == '-12345'
	assert json.encode(IntAlias(-12345)) == '-12345'
	assert json.encode(123.323) == '123.323'
	assert json.encode(FloatAlias(123.323)) == '123.323'
}

fn test_encode_decode_struct_with_f64_array_roundtrips() ! {
	original := F64ArrayRoundtripPayload{
		arr: [0.9716157205240175, 0.9336099585062241]
	}
	encoded := json.encode(original)
	assert encoded == '{"arr":[0.9716157205240175,0.9336099585062241]}'
	assert json.decode[F64ArrayRoundtripPayload](encoded)! == original
}

fn test_non_finite_floats_encode_as_null() {
	nan := math.nan()
	inf := math.inf(1)
	assert json.encode(f32(nan)) == 'null'
	assert json.encode(f32(-inf)) == 'null'
	assert json.encode(FloatAlias(inf)) == 'null'
	assert json.encode([1.5, nan, inf, -inf]) == '[1.5,null,null,null]'
	assert json.encode(F64ArrayRoundtripPayload{ arr: [nan] }) == '{"arr":[null]}'
	assert json.encode(json.Any(inf)) == 'null'
}

fn test_arrays() {
	assert json.encode([1, 2, 3, 4]) == '[1,2,3,4]'
}

fn test_maps() {
	assert json.encode({
		'hi':  0
		'bye': 1
	}) == '{"bye":1,"hi":0}'
}

fn test_enums() {
	assert json.encode(TestEnum.c) == '"c"'
	assert json.encode(EnumAlias(TestEnum.c)) == '"c"'
	assert json.encode(TestEnum.c, enum_as_int: true) == '10'
	assert json.encode(EnumAlias(TestEnum.c), enum_as_int: true) == '10'
	assert json.encode(TestEnum.b) == '"BBB"'
	assert json.encode(EnumAlias(TestEnum.b)) == '"BBB"'
	// Ensure that only `json: ` attrs is applied
	assert json.encode(TestEnum.d) == '"d"'
	assert json.encode(EnumAlias(TestEnum.d)) == '"d"'
}

fn test_enum_json_as_number_attribute() {
	assert json.encode(NumberedTestEnum.a) == '0'
	assert json.encode(NumberedTestEnum.b) == '5'
	assert json.encode(NumberedEnumWrap{
		a: .a
	}) == '{"a":0}'
}

fn test_sumtypes() {
	assert json.encode(Sum(10)) == '10'
	assert json.encode(Sum('hi')) == '"hi"'
	assert json.encode(SumAlias(10)) == '10'
	assert json.encode(SumAlias('hi')) == '"hi"'
}

fn test_basic_structs() {
	assert json.encode(Basic{
		a: 10
		b: 'hi'
		c: true
	}) == '{"a":10,"b":"hi","c":true}'

	assert json.encode(BasicAlias{
		a: 10
		b: 'hi'
		c: true
	}) == '{"a":10,"b":"hi","c":true}'
}

fn test_nested() {
	assert json.encode([
		{
			'hi':  Basic{ a: 1, b: 'a', c: false }
			'bye': Basic{
				a: 2
				b: 'b'
				c: true
			}
		},
		{
			'hi2':  Basic{
				a: 3
				b: 'c'
				c: false
			}
			'bye2': Basic{
				a: 4
				b: 'd'
				c: true
			}
		},
	]) == '[{"bye":{"a":2,"b":"b","c":true},"hi":{"a":1,"b":"a","c":false}},{"bye2":{"a":4,"b":"d","c":true},"hi2":{"a":3,"b":"c","c":false}}]'
	assert json.encode([
		{
			'hi':  Basic{ a: 1, b: 'a', c: false }
			'bye': Basic{
				a: 2
				b: 'b'
				c: true
			}
		},
		{
			'hi2':  Basic{
				a: 3
				b: 'c'
				c: false
			}
			'bye2': Basic{
				a: 4
				b: 'd'
				c: true
			}
		},
	],
		prettify: true
	) == '[
    {
        "bye": {
            "a": 2,
            "b": "b",
            "c": true
        },
        "hi": {
            "a": 1,
            "b": "a",
            "c": false
        }
    },
    {
        "bye2": {
            "a": 4,
            "b": "d",
            "c": true
        },
        "hi2": {
            "a": 3,
            "b": "c",
            "c": false
        }
    }
]'
}

fn test_string_escapes() {
	assert json.encode('normal escapes: ", \\ special control escapes: \b, \n, \f, \t, \r, other control escapes: \0, \u001b') == r'"normal escapes: \", \\ special control escapes: \b, \n, \f, \t, \r, other control escapes: \u0000, \u001b"'
	assert json.encode('ascii, é, 한, 😀, ascii') == r'"ascii, é, 한, 😀, ascii"'
	assert json.encode('ascii, é, 한, 😀, ascii', escape_unicode: true) == r'"ascii, \u00e9, \ud55c, \uD83D\ude00, ascii"'
}

fn test_options() {
	assert json.encode(Opt{none}) == '{}'
	assert json.encode(Opt{99}) == '{"a":99}'
	assert json.encode(OptAlias{none}) == '{}'
	assert json.encode(OptAlias{99}) == '{"a":99}'

	assert json.encode(OptRequiered{none}) == '{"a":null}'
	assert json.encode(OptRequiered{99}) == '{"a":99}'
	assert json.encode(OptRequieredAlias{none}) == '{"a":null}'
	assert json.encode(OptRequieredAlias{99}) == '{"a":99}'
}

fn test_custom_encoders() {
	assert json.encode(CustomString{'hi'}) == '"<<<hi>>>"'
	assert json.encode(CustomStringAlias{'hi'}) == '"<<<hi>>>"'

	assert json.encode(json.Null{}) == 'null'
	assert json.encode(NullAlias{}) == 'null'

	assert json.encode(time.Time{}) == '"0000-01-01T00:00:00.000Z"'
	assert json.encode(TimeAlias{}) == '"0000-01-01T00:00:00.000Z"'

	assert json.encode(big.integer_from_i64(1234567890)) == '1234567890'
	assert json.encode(BigAlias(big.integer_from_i64(1234567890))) == '1234567890'
}

fn test_named_fields() {
	assert json.encode(NamedFields{ a: 1, name: 'john' }) == '{"id":1,"Name":"john"}'
	assert json.encode(NamedFieldsAlias{ a: 1, name: 'john' }) == '{"id":1,"Name":"john"}'
}

fn test_skip_fields() {
	assert json.encode(SkipFields{ a: 1, name: 'john' }) == '{}'
	assert json.encode(SkipFieldsAlias{ a: 1, name: 'john' }) == '{}'
	assert json.encode(SkipFields{ a: 1, name: 'john' },
		prettify: true
	) == '{}'

	assert json.encode(SkipSomeFields{ a: 1, name: 'john' }) == '{"hi":true}'
	assert json.encode(SkipSomeFieldsAlias{ a: 1, name: 'john' }) == '{"hi":true}'
	assert json.encode(SkipSomeFields{ a: 1, name: 'john' },
		prettify: true
	) == '{
    "hi": true
}'
}

fn test_omit_fields() {
	assert json.encode(OmitFields{}) == '{}'
	assert json.encode(OmitFieldsAlias{}) == '{}'

	r1 := OmitemptyRegressionResp{
		options: ['first', 'second']
	}
	r2 := OmitemptyRegressionResp{
		number: &OmitemptyRegressionNumber{0, 0}
	}
	r3 := OmitemptyRegressionResp{
		metadata: {
			'kind': 'test'
		}
	}
	assert json.encode(r1) == '{"options":["first","second"]}'
	assert json.encode(r2) == '{"number":{"min":0,"max":0}}'
	assert json.encode(r3) == '{"metadata":{"kind":"test"}}'
	assert json.encode(OmitemptyRegressionResp{}) == '{}'
	assert json.encode(OmitemptyRegressionResp{
		config: OmitemptyRegressionNumber{
			min: 1
			max: 2
		}
	}) == '{"config":{"min":1,"max":2}}'
}

fn test_pointer_fields() {
	assert json.encode(PointerFields{
		next: &PointerFields{
			next: &PointerFields{
				next: &PointerFields{
					data: 4
				}
				data: 3
			}
			data: 2
		}
		data: 1
	}) == '{"next":{"next":{"next":{"data":4},"data":3},"data":2},"data":1}'
	assert json.encode(PointerFieldsAlias{
		next: &PointerFieldsAlias{
			next: &PointerFieldsAlias{
				next: &PointerFieldsAlias{
					data: 4
				}
				data: 3
			}
			data: 2
		}
		data: 1
	}) == '{"next":{"next":{"next":{"data":4},"data":3},"data":2},"data":1}'
	assert json.encode(PointerFields{
		next: &PointerFields{
			next: &PointerFields{
				next: &PointerFields{
					data: 4
				}
				data: 3
			}
			data: 2
		}
		data: 1
	},
		prettify: true
	) == '{
    "next": {
        "next": {
            "next": {
                "data": 4
            },
            "data": 3
        },
        "data": 2
    },
    "data": 1
}'
}

struct TimeHolder {
	at       time.Time
	maybe    ?time.Time
	ptr      &time.Time
	list     []time.Time
	by_label map[string]time.Time
}

type UnixTimeAlias = time.Time

struct TimeAliasHolder {
	at   UnixTimeAlias
	list []UnixTimeAlias
	opt  ?UnixTimeAlias
	m    map[string]UnixTimeAlias
}

fn test_time_as_unix_covers_time_aliases() {
	t := UnixTimeAlias(time.unix(1608621780))
	assert json.encode(t, time_as_unix: true) == '1608621780'
	holder := TimeAliasHolder{
		at:   t
		list: [t]
		opt:  t
		m:    {
			'k': t
		}
	}
	assert json.encode(holder, time_as_unix: true) == '{"at":1608621780,"list":[1608621780],"opt":1608621780,"m":{"k":1608621780}}'
	assert json.encode(t) == '"2020-12-22T07:23:00.000Z"'
}

fn test_time_as_unix() {
	t := time.unix(1608621780)
	holder := TimeHolder{
		at:       t
		maybe:    t
		ptr:      &t
		list:     [t]
		by_label: {
			'a': t
		}
	}
	assert json.encode(t, time_as_unix: true) == '1608621780'
	assert json.encode(holder, time_as_unix: true) == '{"at":1608621780,"maybe":1608621780,"ptr":1608621780,"list":[1608621780],"by_label":{"a":1608621780}}'
	assert json.encode(t) == '"2020-12-22T07:23:00.000Z"'
	assert json.decode[TimeHolder](json.encode(holder, time_as_unix: true))!.list == [t]
}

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
