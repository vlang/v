// vtest vflags: -autofree
module main

// A static method whose short name collides with a C or plain function
// must keep its own parameter list under -autofree.
struct Conn {
	id int
}

fn Conn.open(id int) Conn {
	return Conn{id}
}

fn Conn.load(id int) Conn {
	return Conn{id}
}

fn load(a string, b string) string {
	return a + b
}

fn test_static_method_name_collision() {
	c := Conn.open(1)
	d := Conn.load(2)
	assert c.id == 1
	assert d.id == 2
	assert load('a', 'b') == 'ab'
}
