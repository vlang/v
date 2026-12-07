import json2

type NullableText = json2.Null | string

type NullAlias = json2.Null

type NullableAlias = NullAlias | string

type OptionalNullVariant = ?json2.Null | string

struct NullablePatch {
	name ?NullableText
	nick ?NullableText
	bio  ?NullableText
}

fn test_encode_explicit_null_sumtype_field() {
	patch := NullablePatch{
		name: NullableText(json2.null)
		nick: NullableText('x')
	}
	assert json2.encode(patch) == '{"name":null,"nick":"x"}'
}

fn test_null_sumtype_values_and_aliases() ! {
	value := NullableText(json2.null)
	assert json2.encode(value) == 'null'
	assert json2.encode([value, NullableText('x')]) == '[null,"x"]'
	assert json2.encode({
		'value': value
	}) == '{"value":null}'
	assert json2.encode(NullableAlias(NullAlias{})) == 'null'
	assert json2.encode(OptionalNullVariant(?json2.Null(json2.null))) == 'null'
	assert json2.encode(json2.Any(json2.null)) == 'null'
	decoded := json2.decode[NullableText]('null')!
	assert decoded is json2.Null
	assert json2.encode(decoded) == 'null'
}
