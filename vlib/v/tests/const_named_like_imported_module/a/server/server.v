@[has_globals]
module server

pub const names = ['a', 'bc']

pub struct Conn {
pub:
	id int
}

pub fn Conn.open(id int) Conn {
	return Conn{
		id: id
	}
}

pub fn (c Conn) next() int {
	return c.id + 1
}

pub fn start() !int {
	return 3
}

pub __global ports = [80, 81]
pub __global limit = 10
pub __global last = Conn{
	id: 8
}
