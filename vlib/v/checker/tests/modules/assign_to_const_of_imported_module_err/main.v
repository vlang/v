module main

import config

fn grow(mut limits config.Limits) {
	limits.size++
}

fn main() {
	config.size = 3
	config.sides[0]++
	config.sides << 3
	config.limits.size += 3
	mut n := 0
	n, config.limits.size = 1, 2
	unsafe {
		config.limits.sides[0] = 3
	}
	grow(mut config.limits)
	println(n)
}
