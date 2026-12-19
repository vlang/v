// vtest vflags: -autofree -gc none

// A `&T{...}` literal that takes a field of a by-value parameter copies it. The
// heap value is kept after the call, but the caller still owns and frees the
// parameter.
struct Stmt {
	name string
}

struct Cursor {
	name string
}

struct Conn {
mut:
	cursors map[string]&Cursor
}

fn (stmt Stmt) declare(mut conn Conn) {
	cursor := &Cursor{
		name: stmt.name
	}
	conn.cursors[stmt.name] = cursor
}

// churn reuses freed buffers, so a dangling string reads different bytes.
fn churn(n int) {
	mut keep := []string{}
	for i in 0 .. n {
		keep << 'zz' + i.str()
	}
}

fn test_heap_literal_param_field() {
	mut conn := Conn{}
	for i in 0 .. 20 {
		s := 'c' + i.str()
		{
			stmt := Stmt{s.clone()}
			stmt.declare(mut conn)
		}
		churn(10)
		cursor := conn.cursors[s] or { panic('no cursor') }
		assert cursor.name == s
	}
}
