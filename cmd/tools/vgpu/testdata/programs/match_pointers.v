fn rep(s &string, v string) {
	unsafe {
		*s = v
	}
}

fn inc(n &int) {
	unsafe {
		*n = *n + 1
	}
}

struct H {
mut:
	s string
	n int
}

fn closed_channel() {
	ch := chan int{cap: 1}
	ch <- 1
	ch.close()
	mut received := []int{}
	mut did_else := false
	select {
		value := <-ch {
			received << value
		}
		else {
			did_else = true
		}
	}
	println(did_else)
	println(received)
	println(ch.len)
	remaining := <-ch
	println(remaining)
}

fn main() {
	closed_channel()
	mut a := 'x'
	rep(a, 'yy')
	println(a)
	rep(&a, 'zz')
	println(a)
	mut n := 3
	inc(n)
	println(n)
	inc(&n)
	println(n)
	mut i := 0
	for i < 3 {
		inc(i)
	}
	println(i)
	both(n, a)
	println(n)
	println(a)
}

fn both(n &int, s &string) {
	unsafe {
		*n = 100
		*s = *s + '!'
	}
}
