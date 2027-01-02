module main

@[noreturn]
fn stop(n int) {
	println('stop')
	exit(n)
}

fn get(n int) !int {
	if n == 0 {
		return error('zero')
	}
	return n
}

fn opt(n int) ?string {
	if n == 0 {
		return none
	}
	return 's'
}

fn pick(n int) int {
	if n == 3 {
		return 4
	}
	panic('pick')
}

fn choose(n string) int {
	match n {
		'1' {
			return 2
		}
		else {
			panic('choose')
		}
	}
}

struct Box {
	n int
}

fn (b Box) len() int {
	return b.n
}

fn main() {
	a := 7
	b := Box{
		n: 3
	}
	s := 'hello'
	println(int_max(a, 9) + int_min(a, 2))
	for i in 2 .. int_min(a, 5) {
		println(i)
	}
	println(max_int)
	println(min_int)
	println(max_i32)
	println(min_i32)
	println(max_u32)
	println(max_u8)
	println(max_i8)
	println(min_i16)
	println(get(2) or { panic(err) })
	get(1) or { panic(err) }
	println(opt(1) or { panic('none') })
	c := opt(1) or {
		eprintln('q')
		stop(3)
	}
	println(c)
	println(pick(3))
	println(choose('1'))
	d := if a == 7 { 1 } else { panic('x') }
	e := match s {
		'hello' { 2 }
		else { stop(9) }
	}
	f := if a == 7 {
		println('y')
		3
	} else {
		println('n')
		panic('x')
	}
	println(d + e + f)
	print('a')
	print(a)
	print(true)
	println('c')
	eprint('')
	flush_stdout()
	flush_stderr()
	println(utf8_char_len(u8(200)))
	println(utf8_char_len(65))
	println(unsafe { tos(s.str, 3) })
	println(unsafe { tos(s.str + 1, 3) })
	println(unsafe { tos_clone(s.str) })
	zeros := [u8(97), 0, 98, 0, 0].bytestr()
	println(unsafe { tos(zeros.str, zeros.len) } == zeros)
	println(unsafe { tos(zeros.str, 4) }.len)
	println(C.access(c'/etc/passwd', 0))
	println(C.getpid() > 0)
	println(unsafe { cstring_to_vstring(C.strerror(2)) })
	file := C.fopen(c'/etc/passwd', c'r')
	println(file != unsafe { nil })
	C.fclose(file)
	println(unsafe { C.sysconf(C._SC_PAGESIZE) } > 0)
	b8 := u8(200)
	println((b8 >> 3) & 15)
	println(b8 << 1)
	println(b8 >> a)
	println(b8 >> (a + 1))
	println(i8(-100) << 1)
	println(u16(65535) << (a + 1))
	println(1 << b.len())
	println(a + b.len() + s.len)
	if a == 7 {
		stop(0)
	}
	panic('not reached')
}
