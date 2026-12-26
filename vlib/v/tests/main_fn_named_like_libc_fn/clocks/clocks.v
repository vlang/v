module clocks

// time has the name of a libc function, and of a function of the program that imports this.
pub fn time(n i64) i64 {
	return n + 100
}

pub fn twice(n i64) i64 {
	return time(time(n))
}
