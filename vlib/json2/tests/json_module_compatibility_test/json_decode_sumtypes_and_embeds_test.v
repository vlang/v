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
