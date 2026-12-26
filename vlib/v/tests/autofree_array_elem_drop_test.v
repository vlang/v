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

struct BatchConn implements Drop {
	id int
}

fn (mut c BatchConn) drop() {
	unsafe {
		closed += '${c.id},'
	}
}

fn test_clear_after_bulk_append_leaves_the_transferred_elements_alive() {
	unsafe {
		closed = ''
	}
	mut all := []BatchConn{}
	mut batch := [BatchConn{3}, BatchConn{4}]
	all << batch
	batch.clear()
	assert unsafe { closed } == ''
	assert all.len == 2
	assert all[0].id == 3 && all[1].id == 4
}

struct WrappedNode {
	name string
}

fn wrap_node(n WrappedNode) WrappedNode {
	return n
}

fn test_struct_literal_returned_by_identity_keeps_its_string() {
	k := 1
	n := wrap_node(WrappedNode{ name: 'a${k}' })
	assert n.name == 'a1'
}
