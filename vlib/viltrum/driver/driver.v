module driver

pub struct DriverId {
pub:
	id int
}

pub struct Ticket {
pub:
	worker int
	token  u64
	fd     int
	gen    u32 // Conn.gen - stale timer can't answer newer conn
	stream u32 // HTTP/2 stream id, 0 for HTTP/1.1
	serial u32 // Pending.serial at park time, to kill timer vs resume race
}

pub enum ResumedErr as u8 {
	none
	timeout
	closed
}

pub struct Resumed {
pub:
	err ResumedErr
	val u64
}

pub struct DriverResume {
pub:
	ticket Ticket
	val    u64
	err    ResumedErr
}

pub interface DriverIo {
mut:
	resume(t Ticket, val u64)
	watch(fd int, read bool, write bool)
	unwatch(fd int)
	wake_at(ns u64)
	resume_err(t Ticket, err ResumedErr)
}

pub interface Driver {
mut:
	readable(mut io DriverIo, fd int)
	writable(mut io DriverIo, fd int)
	tick(mut io DriverIo, now u64)
	close(mut io DriverIo)
}

pub type DriverFactory = fn (mut io DriverIo) !Driver
