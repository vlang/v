// vtest vflags: -autofree -gc none
@[has_globals]
module main

__global current_global_text string

fn read_global_text() string {
	return current_global_text
}

fn test_global_string_return_survives_reassignment() {
	n := 1
	current_global_text = 'a${n}'
	old := read_global_text()
	assert old.str != current_global_text.str
	current_global_text = 'b${n}'
	assert old == 'a1'
	assert current_global_text == 'b1'
}

fn global_string_array_len() int {
	items := [current_global_text]
	return items.len
}

fn global_string_map_len() int {
	items := {
		'a': current_global_text
	}
	return items.len
}

fn test_global_string_survives_array_and_map_literals() {
	current_global_text = 'g'.repeat(21)
	for _ in 0 .. 3 {
		assert global_string_array_len() == 1
		assert global_string_map_len() == 1
		assert current_global_text == 'g'.repeat(21)
	}
}

struct GlobalTextRow {
mut:
	text string
}

__global global_text_row GlobalTextRow
__global global_text_list []string

fn test_global_string_projections_survive_reassignment() {
	n := 1
	global_text_row = GlobalTextRow{'row${n}'}
	global_text_list = ['item${n}']
	field := global_text_row.text
	element := global_text_list[0]
	assert field.str != global_text_row.text.str
	assert element.str != global_text_list[0].str
	global_text_row.text = 'next row'
	global_text_list[0] = 'next item'
	assert field == 'row1'
	assert element == 'item1'
}
