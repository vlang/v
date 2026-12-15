module srv

import ring

pub enum Mux {
	epoll
	ring
}

fn check() {
	assert ring.probe == 256
}

$comptime(check())

pub fn probe() u32 {
	return ring.probe
}
