// vtest vflags: -w
import json2

type Test = []bool | []int | []string | string

struct Some {
	t Test
}

type GetBlockResult = string | GetBlockResultB

struct GetBlockResponse {
	result GetBlockResult
}

struct GetBlockResultB {
	hash          string
	confirmations u64
}

fn test_json_decode_with_sumtype() {
	v1 := json2.decode[Some]('{"t": ["string", "string2"]}')!
	println(v1)
	assert v1.t == Test(['string', 'string2'])

	v2 := json2.decode[Some]('{"t": [11, 22]}')!
	println(v2)
	assert v2.t == Test([11, 22])

	v3 := json2.decode[Some]('{"t": [true, false]}')!
	println(v3)
	assert v3.t == Test([true, false])
}

struct ComplexValue {
	foo string
}

type StringOrComplexValue = ComplexValue | string

fn test_json_decode_with_sumtype_struct_variant_without_type_field() {
	decoded := json2.decode[[]StringOrComplexValue]('["abc",{"foo":"bar"}]')!

	assert decoded.len == 2
	assert decoded[0] == StringOrComplexValue('abc')
	assert decoded[1] == StringOrComplexValue(ComplexValue{
		foo: 'bar'
	})
}

struct OtherComplexValue {
	bar string
}

type AmbiguousStringOrComplexValue = ComplexValue | OtherComplexValue | string

fn test_json_decode_with_sumtype_ambiguous_struct_variant_without_type_field_errors() {
	json2.decode[[]AmbiguousStringOrComplexValue]('[{"foo":"bar"}]') or {
		assert err.msg().contains('could not resolve sumtype `AmbiguousStringOrComplexValue`')
		return
	}
	assert false
}

fn test_json_decode_with_sumtype_struct_field_without_type_field() {
	decoded := json2.decode[GetBlockResponse]('{ "result": { "hash": "00000000c937983704a73af28acdec37b049d214adbda81d7e2a3dd146f6ed09", "confirmations": 743970 } }')!

	assert decoded.result == GetBlockResult(GetBlockResultB{
		hash:          '00000000c937983704a73af28acdec37b049d214adbda81d7e2a3dd146f6ed09'
		confirmations: 743970
	})
}

type ApiDetails = string | map[string]string

fn test_json_decode_with_sumtype_map_variant_without_type_field() {
	api_docs_file := r'
[
	{
		"CloseHandle": [
			"https://learn.microsoft.com/windows/win32/api/handleapi/nf-handleapi-closehandle",
			"Closes an open object handle.",
			"The \n<b>CloseHandle</b> function ...",
			{
				"hObject": "A valid handle to an open object."
			},
			{},
			"If the function succeeds, ..."
		]
	}
]
'
	decoded := json2.decode[[]map[string][]ApiDetails](api_docs_file)!
	close_handle := decoded[0]['CloseHandle'] or { panic('missing CloseHandle docs') }

	assert close_handle.len == 6
	assert close_handle[0] == ApiDetails('https://learn.microsoft.com/windows/win32/api/handleapi/nf-handleapi-closehandle')
	assert close_handle[3] == ApiDetails({
		'hObject': 'A valid handle to an open object.'
	})
	assert close_handle[4] == ApiDetails(map[string]string{})
	assert close_handle[5] == ApiDetails('If the function succeeds, ...')
}

struct Json2 {
	inner []f64
}

struct Json {
	Json2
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

fn test_round_trip_embedded_fields() {
	str := '{"inner":[1,2,3,4,5],"test":1.2}'
	data := json2.decode[Json](str)!
	assert data.inner.len == 5
	assert data.inner[0] == 1.0
	assert data.inner[4] == 5.0
	assert data.test == 1.2

	data_json := json2.encode(data, escape_unicode: true)
	assert data_json == str
}

fn test_encode_array_of_embedded_structs() {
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
	assert json2.encode(list_of_object, escape_unicode: true) == '[{"title":"One good title","description":"this is the first","perex":""},{"title":"Other good title","description":"more one","perex":""},{"title":"Other good title","description":"more one","perex":"good perex"}]'
}

fn test_decode_embedded_fields() {
	str := '{
		"inner": [1, 2, 3, 4, 5],
		"test": 1.0
	}'
	data := json2.decode[Json](str)!
	assert data.inner.len == 5
	assert data.inner[0] == 1.0
	assert data.inner[4] == 5.0
	assert data.test == 1.0
}

struct TestOptionalRawString {
	id   int
	data ?string @[raw]
}

struct TestRawStringifiedObject {
	metadata string @[raw]
}

fn test_raw_opt() {
	test := TestOptionalRawString{
		id:   1
		data: r'"t\ne\ns\nt"'
	}
	encoded := json2.encode(test, escape_unicode: true)
	assert encoded == r'{"id":1,"data":"t\ne\ns\nt"}'
	assert json2.decode[TestOptionalRawString](encoded)!.data? == r'"t\ne\ns\nt"'
}

fn test_raw_none() {
	test := TestOptionalRawString{
		id:   1
		data: none
	}
	encoded := json2.encode(test, escape_unicode: true)
	r := json2.decode[TestOptionalRawString](encoded)!.data
	assert r == none
}

fn test_raw_empty_string() {
	test := TestOptionalRawString{
		id:   1
		data: ''
	}
	encoded := json2.encode(test, escape_unicode: true)
	r := json2.decode[TestOptionalRawString](encoded)!.data or { 'z' }
	assert r == '""'
}

fn test_stringified_object_returns_error_for_raw_field() {
	stringified_json :=
		json2.encode('{"metadata":{"topLevelProperty":{"nestedProperty1":"Value 1"}}}',
			escape_unicode: true
		)
	json2.decode[TestRawStringifiedObject](stringified_json) or {
		assert err.msg().contains('Invalid json: Data: Expected object, but got string')
		return
	}
	assert false
}

pub struct Dto {
pub:
	key      string  @[raw]
	key2     string  @[raw]
	data     ?string @[raw]
	optional ?string @[raw]
}

fn test_main() {
	raw_json := '{
        "key": [1, 2, "test"],
        "key2": { "test": 1 },
        "data": { "test": 1 },
        "optional": "test"
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	// json2 keeps the raw JSON text as written.
	assert dto.data? == '{ "test": 1 }'
}

fn test_none() {
	raw_json := '{
        "key": [1, 2, "test"],
        "optional": "test"
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	assert dto.data == none
	assert dto.optional? == '"test"'
}

fn test_null() {
	raw_json := '{
        "key": [1, 2, "test"],
       \t"key2": null,
        "data": null,
        "optional": "test"
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	assert dto.key2 == 'null'
	assert dto.data? == 'null'
}

fn test_not_set() {
	raw_json := '{
    }'

	dto := json2.decode[Dto](raw_json)!

	println(dto)
	assert dto.data == none
	assert dto.optional == none
}

struct DecodePropagationPerson {
	name string
	age  int
}

fn decode_propagation_person(s string) !DecodePropagationPerson {
	p := json2.decode[DecodePropagationPerson](s)!
	return p
}

fn test_json_decode_result_propagation_in_test_fn() {
	p := json2.decode[DecodePropagationPerson]('{"name":"a","age":3}')!
	assert p.name == 'a'
	assert p.age == 3
	people := json2.decode[[]DecodePropagationPerson]('[{"name":"b"},{"name":"c"}]')!
	assert people.map(it.name) == ['b', 'c']
}

fn test_json_decode_result_propagation_in_result_fn() {
	p := decode_propagation_person('{"name":"d","age":4}')!
	assert p.name == 'd'
	assert p.age == 4
	if _ := decode_propagation_person('{') {
		assert false
	} else {
		assert err.msg().len > 0
	}
}

fn test_json_decode_result_or_block() {
	p := json2.decode[DecodePropagationPerson]('{"name":"e"}') or {
		DecodePropagationPerson{
			name: 'fallback'
		}
	}
	assert p.name == 'e'
	q := json2.decode[DecodePropagationPerson]('not json') or {
		DecodePropagationPerson{
			name: 'fallback'
		}
	}
	assert q.name == 'fallback'
}

type Prices = Price | []Price

pub struct ShopResponseData {
	attributes Attributes
}

struct Attributes {
	price ?Prices
}

struct Price {
	net f64
}

type Animal = Cat | Dog

struct Cat {
	cat_name string
}

struct Dog {
	dog_name string
}

fn test_decode_price_variants() {
	data := '{"attributes": {"price": [{"net": 1, "_type": "Price"}, {"net": 2, "_type": "Price"}]}}'
	entity := json2.decode[ShopResponseData](data) or { panic(err) }
	assert entity == ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1
			}, Price{
				net: 2
			}])
		}
	}

	data2 := '{"attributes": {"price": {"net": 1, "_type": "Price"}}}'
	entity2 := json2.decode[ShopResponseData](data2) or { panic(err) }
	assert entity2 == ShopResponseData{
		attributes: Attributes{
			price: Prices(Price{
				net: 1
			})
		}
	}

	data3 := json2.encode(ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1.2
			}])
		}
	},
		escape_unicode: true
	)
	assert data3 == '{"attributes":{"price":[{"net":1.2,"_type":"Price"}]}}'

	entity3 := json2.decode[ShopResponseData](data3) or { panic(err) }
	assert entity3 == ShopResponseData{
		attributes: Attributes{
			price: Prices([Price{
				net: 1.2
			}])
		}
	}
}

fn test_sum_types() {
	data1 := json2.encode(Animal(Dog{
		dog_name: 'Caramelo'
	}),
		escape_unicode: true
	)
	assert data1 == '{"dog_name":"Caramelo","_type":"Dog"}'

	s := '{"_type":"Cat","cat_name":"Whiskers"}'
	animal := json2.decode[Animal](s) or {
		println(err)
		assert false
		return
	}

	assert animal is Cat
	if animal is Cat {
		assert animal.cat_name == 'Whiskers'
	} else {
		assert false, 'Wrong sumtype decode. In this case animal is a Cat'
	}

	s2 := '[{"_type":"Cat","cat_name":"Whiskers"}, {"_type":"Dog","dog_name":"Goofie"}]'

	animals := json2.decode[[]Animal](s2) or {
		println(err)
		assert false
		return
	}

	assert animals.len == 2
	assert animals[0] is Cat
	assert animals[1] is Dog
	cat := animals[0] as Cat
	dog := animals[1] as Dog
	assert cat.cat_name == 'Whiskers'
	assert dog.dog_name == 'Goofie'

	// The asserts above narrow `animals[0]` to `Cat`. As the json2 README describes, vfmt
	// leaves such an encode to the author, who casts it back to the sum type.
	j := json2.encode(Animal(animals[0]), escape_unicode: true)
	assert j == '{"cat_name":"Whiskers","_type":"Cat"}'
}

type Value = string | i32

struct Node {
	value Value
}

fn test_sum_types_with_i32() {
	data1 := json2.encode([Node{i32(128)}, Node{'mystring'}], escape_unicode: true)
	assert data1 == '[{"value":128},{"value":"mystring"}]'

	node := json2.decode[[]Node](data1) or {
		println(err)
		assert false
		return
	}
	assert node.len == 2
	assert node[0].value == Value(i32(128))
	assert node[1].value == Value('mystring')
}

struct OptionalSumTypeField {
	optional_sumtype ?MySumtype
}

type MySumtype = int | string

fn test_simple() {
	test := OptionalSumTypeField{}
	encoded := json2.encode(test, escape_unicode: true)
	assert dump(encoded) == '{}'
}

struct Result[T] {
	ok     bool
	result T
}

struct User {
	id       int
	username string
}

struct Box[T] {
	items []T
}

fn func[T]() !T {
	text := '{"ok": true, "result":{"id":37467243, "username": "ciao"}}'
	a := json2.decode[Result[T]](text)!
	return a.result
}

fn string_decode[T](text string) !T {
	return json2.decode[T](text)
}

fn open_box[T](text string) ![]T {
	box := string_decode[Box[T]](text)!
	return box.items
}

fn test_decode_with_generic_struct() {
	ret := func[User]()!
	println(ret)
	assert ret.id == 37467243
	assert ret.username == 'ciao'
}

fn test_decode_with_nested_generic_struct() {
	text := '{"items":[{},{"id":37467243,"username":"ciao"},{}]}'
	items := open_box[User](text)!
	assert items.len == 3
	assert items[0].id == 0
	assert items[0].username == ''
	assert items[1].id == 37467243
	assert items[1].username == 'ciao'
	assert items[2].id == 0
	assert items[2].username == ''
}

struct Response[T] {
	time string
	cars []T
}

struct Car {
	brand string
	power int
}

fn string_to_response[T](text string) {
	result := json2.decode[[]Response[T]](text) or { panic(err) }
	println(result)
	assert result.len == 2
	assert result[0].time == '12ms'
	assert result[0].cars[0].brand == 'Ferrari'
	assert result[0].cars[0].power == 232
	assert result[0].cars[1].brand == 'Lamborghini'
	assert result[0].cars[1].power == 345
	assert result[1].time == '12ms'
	assert result[1].cars[0].brand == 'Ferrari'
	assert result[1].cars[0].power == 232
	assert result[1].cars[1].brand == 'Lamborghini'
	assert result[1].cars[1].power == 345
}

fn test_json_decode_with_generic_array() {
	text := '[
{ "time":"12ms",
  "cars":[
	{"brand":"Ferrari","power":232},
	{"brand":"Lamborghini", "power":345}
  ]},
{ "time":"12ms",
  "cars":[
	{"brand":"Ferrari","power":232},
	{"brand":"Lamborghini", "power":345}
  ]}
]'

	string_to_response[Car](text)
}
