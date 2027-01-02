fn valarr_case() {
	mut v := 7
	if v > 0 {
		for i, v in [1, 2] { println(i + v) }
		println(v)
	}
}

fn keyarr_case() {
	mut v := 7
	if v > 0 {
		for v, i in [1, 2] { println(i + v) }
		println(v)
	}
}

fn mutval_case() {
	mut v := 7
	mut a := [1, 2]
	if v > 0 {
		for i, mut v in a { v += i }
		println('${v} ${a}')
	}
}

fn loop2_case() {
	for i, v in [1, 2] {
		if i == 1 {
			for j, v in [5] { println(i + v + j) }
		}
	}
}

fn f_par2(v int) {
	if v > 0 {
		for j, v in [5] { println(v + j) }
	}
}

fn par2_case() { f_par2(1) }

struct DF1 {
mut:
	x []u8
	h []u32
}

@[unsafe]
fn (mut d DF1) free() {
	d.x.free()
	d.h.free()
	s := 'ab'.repeat(2)
	s.free()
	println('freed')
}

fn f1_case() {
	mut d := DF1{[u8(1)], [u32(2)]}
	unsafe { d.free() }
}

fn main() {
	valarr_case()
	keyarr_case()
	mutval_case()
	loop2_case()
	par2_case()
	f1_case()
}
