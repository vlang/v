module main

$if windows {
	fn target() string {
		return 'windows'
	}
} $else {
	fn target() string {
		return 'other'
	}
}

struct Point {
	x int
}

fn (p Point) where() string {
	return '${@METHOD} ${@FN} ${@STRUCT} ${@LINE}'
}

fn word_size() int {
	$if x32 {
		return 32
	}
	return 64
}

fn order() string {
	$if big_endian {
		return 'big'
	} $else {
		return 'little'
	}
}

fn blanks(_ string, _ int, last int) int {
	return last
}

fn split(text string) ?(string, int) {
	if text.len < 2 {
		return none
	}
	return text[1..], text.len
}

fn checked(n int) !(int, bool, string) {
	if n < 0 {
		return error('negative')
	}
	return n, n > 2, 'n${n}'
}

fn main() {
	println(target())
	println(Point{}.where())
	println(word_size())
	println(order())
	println(blanks('a', 1, 2))
	flags := $if solaris || qnx { 4 } $else $if darwin && !(linux || openbsd) { 3 } $else { 2 }
	println(flags)
	$if fast_math || debug || custom ? {
		println('unexpected')
	}
	println($if @BACKEND == 'no such backend' { 1 } $else { 2 })
	println(@FN + ':${@LINE}:${@COLUMN}')
	println(@OS + @PLATFORM + @MOD)
	println(@VEXEROOT == @VROOT)
	println(@FILE.len > @DIR.len && @DIR.len >= @VMODROOT.len)
	for text in ['a', 'bcd'] {
		if tail, size := split(text) {
			println('${tail} ${size}')
		} else {
			println('short')
		}
	}
	for n in [-1, 1, 5] {
		if mut value, _, name := checked(n) {
			value += 10
			println('${value} ${name}')
		} else {
			println(err)
		}
	}
	if word_size() == 32 {
		println('small')
	} else if _, size := split('xyz') {
		println(size)
	}
}
