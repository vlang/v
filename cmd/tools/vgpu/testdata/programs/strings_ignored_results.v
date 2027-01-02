struct Log {
mut:
	lines []string
}

fn (mut l Log) add(line string) !int {
	l.lines << line
	if line.len > 3 {
		return error('long ${line}')
	}
	return l.lines.len
}

fn first(n int) ?string {
	println('first ${n}')
	if n > 0 {
		return 'x'.repeat(n)
	}
	return none
}

fn fails() ! {
	return error('fails')
}

// V ignores the failures of calls that are statements, also in the last one of a function.
fn ignores(c bool) ! {
	if c {
		fails()
	}
	first(0)
	fails()
}

fn pair(n int) ?(int, string) {
	if n > 0 {
		return n, 'p${n}'
	}
	return none
}

fn pick(a int, b int, c int) string {
	n, s := pair(a) or {
		pair(b) or {
			println('last')
			if c == 0 {
				return 'none'
			}
			c, 'c'
		}
	}
	return '${n} ${s}'
}

fn assign(a int, b int) string {
	mut n, mut s := pair(a) or { pair(b) or { -1, 'default' } }
	n++
	s += '.'
	m := n
	n, s = pair(a - 1) or { pair(b - 1) or { m * 2, s } }
	return '${n} ${s}'
}

fn passes(a int, b int) ?string {
	n, s := pair(a) or { pair(b)? }
	return s + n.str()
}

fn main() {
	mut l := Log{}
	l.add('one')
	l.add('three')
	for i in 0 .. 2 {
		first(i)
	}
	ignores(true) or { println('not reached') }
	x := if l.lines.len == 2 {
		first(2)
		7
	} else {
		8
	}
	println('${x} ${l.lines}')
	println(pick(1, 2, 3))
	println(pick(0, 2, 3))
	println(pick(0, 0, 3))
	println(pick(0, 0, 0))
	println(assign(3, 4))
	println(assign(1, 4))
	println(assign(0, 1))
	println(assign(0, 0))
	println(passes(1, 0) or { '-' })
	println(passes(0, 2) or { '-' })
	println(passes(0, 0) or { '-' })
	fails() or {
		unsafe { err.free() }
	}
	fails() or {
		unsafe { err.free() }
		println('freed')
	}
}
