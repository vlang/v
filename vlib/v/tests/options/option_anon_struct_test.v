struct Foo {
	a ?struct {
		name string
	}
}

fn test_optional_anonymous_struct_field() {
	t := Foo{}
	assert '${t}' == 'Foo{
    a: Option(none)
}'

	t2 := Foo{
		a: struct {
			name: 'foo'
		}
	}
	assert '${t2}' == "Foo{
    a: Option(struct {
        name: 'foo'
    })
}"
}

fn opt(params ?struct { name string surname string }) {
	if params == none {
		assert '${params}' == 'Option(none)'
	}
	if params != none {
		assert '${params}' == "struct {
    name: 'foo'
    surname: 'bar'
}"
	}
}

fn test_optional_anonymous_struct_argument() {
	opt(none)
	opt(struct { name: 'foo', surname: 'bar' })
}
