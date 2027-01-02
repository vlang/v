struct Eof {
	Error
}

struct Detail {
	Error
	line int
	text string
}

fn (d Detail) msg() string {
	return 'line ${d.line}: ${d.text}'
}

struct Coded {
	n int
}

fn (c Coded) msg() string {
	return 'coded'
}

fn (c Coded) code() int {
	return c.n
}

fn read(n int) !int {
	if n == 1 { return Eof{} }
	if n == 2 { return Detail{ line: 7, text: 'bad' } }
	if n == 3 { return error('plain') }
	if n == 4 { return error_with_code('coded', 5) }
	return n
}

fn show(d Detail) int {
	return d.line + d.text.len
}

fn check_0() {
	for i in 1 .. 6 {
		n := read(i) or {
			println(err is Eof)
			println(err is Detail)
			println(err !is Eof)
			if err is Eof {
				println('eof')
			} else if err is Detail {
				println(err.line)
				println(err.text)
				println(err.msg())
			} else {
				println(err)
			}
			0
		}
		println(n)
	}
}

fn check_1() {
	read(2) or {
		println(err is Detail && err.line == 7)
		println(err !is Detail || err.line == 8)
		if err is Detail {
			println(show(err))
			d := err
			println(d.text)
			println('${err.line}')
		}
	}
}

fn check_2() {
	if v := read(2) {
		println(v)
	} else {
		if err is Detail {
			println(err.line)
			read(1) or {
				println(err is Eof)
				println(err.msg())
			}
		}
	}
}

fn f3(e IError) string {
	if e is Detail { return e.text }
	return if e is Eof { 'eof' } else { e.msg() }
}

fn check_3() {
	read(1) or { println(f3(err)) }
	read(2) or { println(f3(err)) }
	read(3) or { println(f3(err)) }
}

fn check_4() {
	read(2) or {
		if err !is Detail { return }
		println(err.line)
	}
}

fn check_5() {
	read(4) or {
		println(err.code())
		println(err is Eof)
		println(err)
	}
}

fn f6(n int) !int {
	if n == 0 { return Coded{ n: 3 } }
	return 1
}

fn check_6() {
	f6(0) or {
		println(err is Coded)
		println(err.code())
		if err is Coded { println(err.n) }
	}
}

fn main() {
	check_0()
	check_1()
	check_2()
	check_3()
	check_4()
	check_5()
	check_6()
}
