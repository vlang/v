// vtest ownership
struct Tag {
	label string
}

fn test_array_insert_prepend_local_element() {
	n := 2
	mut rows := [['a ${n}']]
	extra := ['c ${n}']
	rows.insert(0, extra)
	rows.prepend(['d ${n}'])
	assert rows == [['d 2'], ['c 2'], ['a 2']]
	mut tags := [Tag{'a ${n}'}]
	item := Tag{'b ${n}'}
	tags.insert(0, item)
	assert tags.len == 2 && tags[0].label == 'b 2'
	mut maps := [{
		'a': '${n}'
	}]
	m := {
		'b': '${n}'
	}
	maps.prepend(m)
	assert maps.len == 2 && maps[0]['b'] == '2'
}
