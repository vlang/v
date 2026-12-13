type Sum = int | string
type SumAlias = Sum

fn test_alias_sumtype_smartcast() {
	a_int := SumAlias(Sum(10))
	if a_int is int {
		assert a_int == 10
	}

	a_str := SumAlias('foo')
	if a_str is string {
		assert a_str == 'foo'
	}
}

type GenericSumtypeAliasValue[T] = string | int | T

fn generic_sumtype_alias_accepts_int_literal[T](value GenericSumtypeAliasValue[T]) int {
	_ = value
	return 0
}

fn test_generic_sumtype_alias_accepts_int_literal() {
	assert generic_sumtype_alias_accepts_int_literal(5) == 0
}

type AliasString = string

type AliasValue = AliasString | int | string

struct AliasHolder {
	value AliasValue
}

fn test_alias_variant_in_struct_init() {
	holder := AliasHolder{
		value: AliasString('value')
	}
	assert holder.value is AliasString
	assert holder.value as AliasString == 'value'
}
