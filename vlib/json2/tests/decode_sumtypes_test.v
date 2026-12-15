import json2

// `Any` here is a main sum type, distinct from `json2.Any`.
type Any = string | f32 | bool

fn test_main_sum_type_str_does_not_use_the_imported_homonym() {
	values := [Any('hi'), Any(true)]
	assert values.str() == "[Any('hi'), Any(true)]"
	assert '${Any(true)}' == 'Any(true)'
	assert json2.Any('x').str() == 'x'
}

fn test_decode_into_main_sum_type_named_any() {
	assert json2.decode[Any]('"hi"')! == Any('hi')
	assert json2.decode[Any]('true')! == Any(true)
	assert json2.decode[Any]('1.5')! == Any(f32(1.5))
}

fn test_decode_arrays_into_main_sum_type_named_any() {
	assert json2.decode[[]Any]('["hi",true,1.5]')! == [Any('hi'), Any(true), Any(f32(1.5))]
	assert json2.decode[[][]Any]('[["hi"],[true]]')! == [[Any('hi')], [Any(true)]]
	assert json2.decode[[]json2.Any]('["hi",true]')! == [json2.Any('hi'), json2.Any(true)]
}

fn test_decode_nested_fixed_arrays_into_main_sum_type_named_any() {
	decoded := json2.decode[[][2]Any]('[["hi",true],[1.5,"bye"]]')!
	assert decoded.len == 2
	first := decoded[0]
	second := decoded[1]
	assert first[0] == Any('hi')
	assert first[1] == Any(true)
	assert second[0] == Any(f32(1.5))
	assert second[1] == Any('bye')
}

fn test_decode_nested_maps_into_main_sum_type_named_any() {
	decoded := json2.decode[[]map[string]Any]('[{"a":"hi"},{"b":true}]')!
	a := decoded[0]['a'] or { panic('missing a') }
	b := decoded[1]['b'] or { panic('missing b') }
	assert a == Any('hi')
	assert b == Any(true)
	assert json2.decode[map[string][2]Any]('{"a":["hi",true]}')!['a'][1] == Any(true)
}

type NullOrText = json2.Null | string

type NullAlias = json2.Null

type AliasOrText = NullAlias | string

type OptionalNullOrText = ?json2.Null | string

type NullArrayOrText = []json2.Null | string

struct NullablePatch {
	name ?NullOrText
	nick ?NullOrText
	bio  ?NullOrText
}

fn test_sumtype_null_encodes_as_json_null() {
	assert json2.encode(NullOrText(json2.null)) == 'null'
	assert json2.encode(NullOrText('x')) == '"x"'
	assert json2.encode(AliasOrText(NullAlias{})) == 'null'
	assert json2.encode(OptionalNullOrText(?json2.Null(json2.null))) == 'null'
	assert json2.encode(NullArrayOrText([json2.null])) == '[null]'
	assert json2.encode([NullOrText(json2.null), NullOrText('x')]) == '[null,"x"]'
	assert json2.encode({
		'name': NullOrText(json2.null)
	}) == '{"name":null}'
	assert json2.encode(NullablePatch{
		name: NullOrText(json2.null)
		nick: NullOrText('x')
	}) == '{"name":null,"nick":"x"}'
}

fn test_sumtype_null_decodes_into_null_variant() ! {
	assert json2.decode[NullOrText]('null')! is json2.Null
	assert json2.decode[AliasOrText]('null')! is NullAlias
	values := json2.decode[[]NullOrText]('[null,"x"]')!
	assert values[0] is json2.Null
	assert values[1] == NullOrText('x')
	assert json2.encode(values) == '[null,"x"]'
}
