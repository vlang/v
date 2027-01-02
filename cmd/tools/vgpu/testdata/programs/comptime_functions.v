type Number = fn (int) int

struct Counter {
mut:
	n int
}

struct Holder {
	call Number @[required]
	name string
}

fn double(x int) int {
	return x * 2
}

fn apply(f fn (int) int, x int) int {
	return f(x)
}

fn adder(n int) Number {
	return fn [n] (x int) int {
		return x + n
	}
}

fn joiner(k int, sep string) fn (int, string) string {
	return fn [k, sep] (a int, s string) string {
		return '${a * k}${sep}${s}'
	}
}

fn change(f fn (mut c Counter)) int {
	mut c := Counter{1}
	f(mut c)
	return c.n
}

fn bump(mut c Counter) {
	c.n++
}

fn fill(f fn (mut list []int, n int)) int {
	mut list := [1]
	f(mut list, 4)
	return list.len
}

fn parse(f fn (int) !int) {
	println(f(1) or { -1 })
	println(f(0) or {
		println(err)
		-2
	})
}

// A mut argument stays a reference in a closure.
fn touch(mut c Counter) {
	h := fn [mut c] () {
		c.n += 10
	}
	h()
	h()
	println(c.n)
}

fn (mut c Counter) later() {
	h := fn [c] () {
		println(c.n)
	}
	c.n = 77
	h()
}

fn literals() {
	f := fn (x int) int {
		defer {
			println('leave ${x}')
		}
		if x > 2 {
			return x + 1
		}
		println('small')
		return 0
	}
	println(f(3))
	println(f(2))
	println(apply(fn (x int) int {
		return x * 3
	}, 4))
	println(fn () int {
		return 4
	}())
	fn () {
		println('now')
	}()
	pair := fn (a int) (int, string) {
		return a + 1, 'z'
	}
	x, y := pair(3)
	println('${x}${y}')
	println(change(fn (mut c Counter) {
		c.n = 7
	}))
	println(change(bump))
	println(fill(fn (mut list []int, n int) {
		list << n
	}))
	parse(fn (x int) !int {
		if x == 0 {
			return error('zero')
		}
		return x + 1
	})
	list := [double, fn (x int) int {
		return x + 1
	}]
	for g in list {
		println(g(5))
	}
}

fn closures() {
	a := 1
	s := 'x'
	b := true
	h := fn [a, s, b] (n int) string {
		return '${a + n}${s}${b}'
	}
	println(h(5))
	mut c := Counter{4}
	// The closure has its own copy, which keeps its changes between the calls.
	k := fn [mut c] () int {
		c.n++
		return c.n
	}
	c.n = 9
	println(k())
	println(k())
	println(c.n)
	mut n := 5
	m := fn [mut n] (x int) int {
		n += x
		return n
	}
	println(m(3))
	println(m(3))
	println(n)
	f := joiner(3, '-')
	g := joiner(4, '+')
	println(f(1, 'a'))
	println(g(2, 'b'))
	println(f(5, 'c'))
	mut adders := []Number{}
	for i in 0 .. 3 {
		adders << adder(i)
		adders << fn [i] (x int) int {
			return x * i
		}
	}
	for each in adders {
		println(each(5))
	}
	holder := Holder{
		call: adder(2)
		name: 'add'
	}
	println(holder.call(4))
	twice := fn [holder] (x int) int {
		return holder.call(holder.call(x))
	}
	println(twice(1))
	nested := fn [a] (x int) int {
		inner := fn [a, x] (y int) int {
			return (a + 1) * x * y
		}
		return inner(3) + inner(4)
	}
	println(nested(5))
	touch(mut c)
	println(c.n)
	c.later()
}

fn (c &Counter) plus(y int) int {
	return c.n + y
}

fn (c &Counter) get() int {
	return c.n
}

fn (mut c Counter) add(y int) {
	c.n += y
}

fn add_to(mut c Counter, y int) {
	c.n += y
}

fn sum(first int, rest ...int) int {
	mut total := first
	for x in rest {
		total += x
	}
	return total
}

fn threads() {
	mut c := &Counter{3}
	t := spawn c.plus(4)
	println(t.wait())
	u := spawn c.get()
	println(u.wait())
	v := spawn c.add(4)
	v.wait()
	println(c.n)
	w := spawn add_to(mut c, 5)
	w.wait()
	println(c.n)
	f := double
	t2 := spawn f(4)
	println(t2.wait())
	k := 5
	g := fn [k] (x int) int {
		return x * k
	}
	t3 := spawn g(7)
	println(t3.wait())
	t4 := spawn fn [k] (x int) int {
		return k + x
	}(6)
	println(t4.wait())
	t5 := spawn sum(1, 2, 3)
	println(t5.wait())
	t6 := spawn sum(1)
	println(t6.wait())
	done := chan int{}
	spawn fn [done] () {
		done <- 5
	}()
	println(<-done)
}

fn main() {
	literals()
	closures()
	threads()
}
