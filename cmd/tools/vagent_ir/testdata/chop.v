module main

import os
import strings

fn dead_fn() string {
	return os.args.join(',')
}

fn helper(n int) string {
	return strings.repeat_string('=', n)
}

fn handle(n int) string {
	return helper(n)
}

fn main() {
	println(handle(2))
}
