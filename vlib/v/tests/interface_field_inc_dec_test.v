interface Counter {
mut:
	n int
}

struct Plain {
mut:
	n int
}

fn bump(mut c Counter) {
	c.n++
	c.n--
	c.n++
}

fn test_postfix_inc_dec_on_interface_field() {
	mut a := &Plain{
		n: 5
	}
	mut c := Counter(a)
	bump(mut c)
	assert a.n == 6
}
