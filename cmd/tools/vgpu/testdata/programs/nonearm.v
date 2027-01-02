module main

struct Item {
	n int
}

enum Color {
	red
	green
	blue
}

fn opt(n int) ?int {
	if n > 5 {
		return none
	}
	return n
}

fn res(n int) !int {
	if n > 5 {
		return error('big ${n}')
	}
	return n
}

fn index(args []string) ?int {
	for i, arg in args {
		if arg.starts_with('-') {
			continue
		}
		if arg == 'run' && i + 1 < args.len {
			return if args[i + 1].ends_with('.wasm') { i + 1 } else { none }
		}
		return if arg.ends_with('.wasm') { i } else { none }
	}
	return none
}

fn chain(n int) ?int {
	defer {
		println('left ${n}')
	}
	return if n > 2 {
		none
	} else if n == 1 {
		n * 10
	} else {
		opt(n)
	}
}

fn never(n int) ?int {
	return if n > 1 { none } else { none }
}

fn color(c Color) ?string {
	return match c {
		.red { 'r' }
		.green { none }
		.blue { 'b' }
	}
}

fn name(s string) !&Item {
	return match s {
		'one' { &Item{1} }
		'two' { error('no ${s}') }
		else { error_with_code('other', 3) }
	}
}

fn list(n int) ?[]string {
	return if n > 1 {
		['a', 'b']
	} else if n == 1 {
		[]
	} else {
		none
	}
}

fn both(n int) !int {
	return if n > 1 {
		res(n)
	} else if n == 1 {
		error('one')
	} else {
		res(n + 7)!
	}
}

fn main() {
	println(index(['-g', 'run', 'x.wasm']) or { -1 })
	println(index(['run', 'x.v']) or { -1 })
	println(index(['x.wasm']) or { -1 })
	println(index(['x.v']) or { -1 })
	for n in 0 .. 4 {
		println(chain(n) or { -1 })
		println(never(n) or { -2 })
		if l := list(n) {
			println(l.len)
		} else {
			println('no list')
		}
	}
	for c in [Color.red, .green, .blue] {
		println(color(c) or { 'none' })
	}
	for s in ['one', 'two', 'three'] {
		item := name(s) or {
			println('${err.msg()} ${err.code()}')
			continue
		}
		println(item.n)
	}
	for n in [0, 1, 2, 9] {
		println(both(n) or {
			println(err.msg())
			-3
		})
	}
}
