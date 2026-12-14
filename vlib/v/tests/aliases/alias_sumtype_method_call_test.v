import v.tests.same_name_types_str_methods.withstr

type MyType = withstr.Any

struct Data {
	prop MyType
}

fn test_alias_sumtype_method_call() {
	value := withstr.Any({
		'a': withstr.Any('a')
		'b': withstr.Any(1)
	})
	data := Data{value}
	text := data.prop.str()
	println(text)
	assert text == 'withstr-any'
}
