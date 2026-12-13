interface Value {}

struct CreateRegionData {
	name          string
	currency_code string
	tax_rate      f32
	tax_code      string @[omitempty]
	countries     []string
	includes_tax  bool @[omitempty]
}

fn test_interface_array_init_from_strings() {
	rd := CreateRegionData{}
	id := 'bro'
	the_array := [Value(id), rd.name]
	println(the_array)
	assert '${the_array}' == "[Value('bro'), Value('')]"
}

fn test_append_int_to_interface_array() {
	mut a := []string{len: 10}
	mut v := []Value{}
	for i := 0; i < a.len; i++ {
		v << i
	}
	assert v[0] == Value(0)
}
