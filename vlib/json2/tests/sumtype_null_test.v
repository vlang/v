import json2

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
