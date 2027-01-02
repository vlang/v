// Calls on the results of calls, blocks and mutable arguments that are parts of immutable values.
struct Sub {
mut:
	n int
}

struct Base {
	sub Sub
	m   map[string]int
}

struct Item {
	Base
	ro     Sub
	items  []int
	fixed  [3]int
	parts  []Sub
	parent &Sub = unsafe { nil }
mut:
	n   int
	own Sub
}

fn (t Item) next() Item {
	return Item{
		...t
		n: t.n + 1
	}
}

fn (t Item) list() []Item {
	return [t, t.next()]
}

fn (t Item) write(limit int) !int {
	println('write ${t.n}')
	if t.n > limit {
		return error('too large')
	}
	return t.n
}

fn (t Item) put(limit int) ! {
	println('put ${t.n}')
	if t.n > limit {
		return error('too large')
	}
}

fn (t Item) show() {
	println('show ${t.n}')
}

fn (t Item) change() {
	inc(mut t.ro)
	println(t.ro.n)
}

fn add(mut a []int) {
	a << 1
}

fn inc(mut s Sub) {
	s.n++
}

fn fix(mut a [3]int) {
	a[1] = 9
}

fn set(mut m map[string]int) {
	m['q'] = 3
}

fn param(t Item) {
	inc(mut t.own)
	println(t.own.n)
}

fn chains(limit int) ! {
	t := Item{}
	t.next().show()
	t.list()[1].next().show()
	t.next().put(limit) or { println('caught ${err}') }
	t.next().next().write(limit)!
	t.next().next().next().put(limit)!
	println('end')
}

fn blocks(n int) int {
	x := n
	{
		defer {
			println('deferred')
		}
		y := x + 1
		println(y)
		{
			z := y + 1
			println(z)
		}
	}
	{
		y := 'text'
		println(y)
		if n == 2 {
			return 7
		}
	}
	for i in 0 .. 3 {
		{
			if i == 1 {
				continue
			}
			println(i)
		}
	}
	return x
}

fn parts() {
	t := Item{}
	u := t
	inc(mut t.own)
	v := t
	inc(mut t.own)
	println('${t.own.n} ${u.own.n} ${v.own.n}')
	param(t)
	t.change()
	println('${t.own.n} ${t.ro.n}')
	add(mut t.items)
	add(mut t.items)
	fix(mut t.fixed)
	set(mut t.m)
	inc(mut t.Base.sub)
	println('${t.items.len} ${t.fixed[1]} ${t.m['q']} ${t.sub.n}')
	a := [Sub{1}, Sub{2}]
	b := a
	inc(mut a[1])
	println('${a[1].n} ${b[1].n}')
	mut all := []Item{}
	for _ in 0 .. 3 {
		all << t
		inc(mut t.own)
	}
	for x in all {
		println(x.own.n)
	}
	f := fn [t] () int {
		return t.own.n
	}
	inc(mut t.own)
	println('${f()} ${t.own.n}')
}

fn leave(n int) {
	Item{
		n: n
	}.put(0) or {
		println('leave ${err}')
		exit(0)
		return
	}
}

fn main() {
	chains(1) or { println('failed ${err}') }
	chains(5) or { println('failed ${err}') }
	println(blocks(1))
	println(blocks(2))
	parts()
	$if 'arm64' == 'c' {
		println('same')
	} $else {
		println('different')
	}
	$if "c" == 'c' && 'a' != 'b' {
		println('same')
	}
	leave(0)
	leave(1)
	println('not reached')
}
