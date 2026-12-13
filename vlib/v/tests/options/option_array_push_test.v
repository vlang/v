pub struct Struct1 {
pub mut:
	strings ?[]string
}

fn test_push_to_optional_array_field() {
	mut s1 := Struct1{}
	assert s1.strings == none
	s1.strings = []
	assert s1.strings? == []
	s1.strings? << ['foo']
	s1.strings? << ['bar']
	dump(s1)
	assert s1.strings? == ['foo', 'bar']

	s1.strings = []
	assert s1.strings? == []

	s1.strings? << ['foo']
	assert s1.strings? == ['foo']
}

fn test_dump_array_opt_push_string() {
	mut vals := []?string{cap: 4}
	vals << none
	vals << 'a'
	vals << 'b'
	vals << 'c'

	t := dump(vals[0])
	assert t == none

	t2 := vals[0]
	assert t2 == none

	assert vals.len == 4
}

fn test_option_array_compare_after_push_none() {
	mut a := []?int{}
	a << none
	assert a == [?int(none)]
}
