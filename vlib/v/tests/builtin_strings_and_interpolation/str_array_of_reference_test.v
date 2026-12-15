fn test_creating_an_array_of_string_reference() {
	names := ['John', 'Paul', 'George', 'Ringo']
	a := unsafe { [&names[0], &names[1]] }
	println(a[0])
	println(a)
	assert '${a}' == "[&'John', &'Paul']"
	assert typeof(a[0]).name == '&string'
}

fn test_pushing_to_an_array_of_string_references() {
	mut a := []&string{}
	v1 := 'abc'
	v2 := 'def'
	a << &v1
	a << &v2
	assert *(a[0]) == 'abc'
	assert *(a[1]) == 'def'
}

fn test_string_array_of_ref_type() {
	a := unsafe { []&int{len: 2} }
	println(a)
	assert '${a}' == '[nil, nil]'
}

type Issue24154Order = Issue24154Asset

struct Issue24154Asset {
	id string
}

fn test_string_array_of_ref_alias_struct() {
	mut list_orders := []&Issue24154Order{}
	list_orders << &Issue24154Order{
		id: '2'
	}
	list_orders << &Issue24154Order{
		id: '3'
	}
	s := '${list_orders}'
	assert s.contains("id: '2'")
	assert s.contains("id: '3'")
}

fn test_string_fixed_array_of_ref_alias_struct() {
	list_orders := [&Issue24154Order{
		id: '4'
	}, &Issue24154Order{
		id: '5'
	}]!
	s := '${list_orders}'
	assert s.contains("id: '4'")
	assert s.contains("id: '5'")
}
