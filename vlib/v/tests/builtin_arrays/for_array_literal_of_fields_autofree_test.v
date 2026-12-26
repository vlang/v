// vtest ownership
struct Message {
	a []string
	b []string
}

fn test_for_array_literal_of_struct_fields() {
	n := 1
	m := Message{['r ${n}'], []}
	mut seen := []string{}
	for list in [m.a, m.b] {
		seen << list.join(',')
	}
	assert seen == ['r 1', '']
}
