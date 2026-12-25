// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// Overwriting an array element or clearing the array must drop the old values.
__global closed string

struct Conn implements Drop {
	id int
}

fn (mut c Conn) drop() {
	unsafe {
		closed += '${c.id},'
	}
}

fn test_array_overwrite_and_clear_drop_old_elements() {
	unsafe {
		closed = ''
	}
	mut conns := [Conn{1}]
	conns[0] = Conn{2}
	assert unsafe { closed } == '1,'
	unsafe {
		closed = ''
	}
	conns.clear()
	assert unsafe { closed } == '2,'
}
