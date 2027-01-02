fn count() int {
	unsafe {
		mut static n := 40
		n++
		n += 1
		return n
	}
}

@[unsafe]
fn first() bool {
	mut static done := false
	if done {
		return false
	}
	done = true
	return true
}

@[unsafe]
fn text() string {
	mut static s := 'a'
	s += 'b'
	return s
}

fn main() {
	println(count())
	println(unsafe { first() })
	println(unsafe { first() })
	unsafe { text() }
	println(unsafe { text() })
	t := spawn count()
	println(t.wait())
	f := fn () int {
		unsafe {
			mut static n := -3
			n -= 3
			return n
		}
	}
	f()
	println(f())
	if count() > 0 {
		unsafe {
			mut static n := 'other'
			println(n)
		}
	}
}
