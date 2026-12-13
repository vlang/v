pub type Command = Assign | Call

pub struct Assign {}

pub struct Call {
mut:
	text string
}

fn test_sumtype_pointer_to_array_element() {
	mut command_arr_ptr := [&Command(Call{})]
	mut command_arr_el_ptr := &command_arr_ptr[0] // type is && ?

	match mut command_arr_el_ptr {
		Call {
			command_arr_el_ptr.text = 'foo'
		}
		Assign {}
	}

	if mut command_arr_el_ptr is Call {
		assert command_arr_el_ptr.text == 'foo'
	} else {
		assert false
	}

	assert unsafe { typeof(command_arr_el_ptr) == 'Call' }
	assert unsafe { typeof(command_arr_ptr) == '[]&Command' }
}

struct Parse {
mut:
	stack []&Element
}

struct Balise {}

struct RawText {
	s string
}

type Element = Balise | RawText

fn (mut p Parse) process_open_tag() string {
	mut last := &p.stack[0]
	if mut last is RawText {
		println(last)
		return last.s
	} else {
		return ''
	}
}

fn test_sumtype_with_reference() {
	mut parse := Parse{
		stack: [&Element(RawText{'raw'})]
	}
	assert parse.process_open_tag() == 'raw'
}
