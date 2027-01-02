interface Touchable {
	touch()
	count() int
}

struct Sub {
mut:
	n    int
	list []int
}

struct Group {
mut:
	n     int
	sub   Sub
	subs  []Sub
	items []int
	names map[string]Sub
	other &Sub = unsafe { nil }
}

fn (mut s Sub) inc() {
	s.n++
	s.list << s.n
}

fn (mut g Group) bump() int {
	g.n++
	g.items << g.n
	g.sub.n += 2
	return g.n
}

fn (mut g Group) replace() {
	g = Group{
		n: 50
	}
}

fn show(g Group) {
	println('${g.n} ${g.sub.n} ${g.items.len} ${g.names.len} ${g.sub.list.len}')
}

// The receiver is a reference, so the method changes the variable of the caller.
fn (g &Group) touch() {
	unsafe {
		g.bump()
	}
}

fn (g &Group) touch_twice() int {
	return g.bump() + g.bump()
}

fn (g &Group) deep() {
	g.sub.inc()
	g.subs[0].inc()
	g.names['a'].inc()
	g.names['b'].inc()
	g.items.insert(0, 9)
	g.names.delete('a')
}

fn (g &Group) set() {
	unsafe {
		g.n = 7
		g.sub.n = 8
		g.items << 3
		g.names['x'] = Sub{}
	}
}

fn (g &Group) renew() {
	unsafe { g.replace() }
}

fn (g &Group) count() int {
	return g.n
}

fn (g &Group) chain() {
	g.touch()
	println(g.touch_twice())
	argument(g)
}

fn (g &Group) itself() &Group {
	return unsafe { g }
}

fn (g Group) value() int {
	return g.n
}

fn argument(g &Group) int {
	return unsafe { g.bump() }
}

fn linked(g Group) {
	g.other.inc()
}

fn main() {
	mut g := Group{
		n:    1
		subs: [Sub{}]
	}
	before := g
	g.touch()
	show(g)
	show(before)
	g.deep()
	show(g)
	println('${g.subs[0].n} ${g.names['b'].n} ${g.items[0]}')
	g.set()
	show(g)
	g.chain()
	show(g)
	same := g.itself()
	g.n = 4
	show(same)
	g.touch()
	show(same)
	println(same.value())
	g.renew()
	show(g)
	first := Group{
		n: 1
	}
	second := first
	second.touch()
	show(first)
	show(second)
	mut groups := [Group{
		n: 1
	}]
	kept := groups[0]
	groups[0].touch()
	show(kept)
	show(groups[0])
	println(Group{
		n: 3
	}.touch_twice())
	mut sub := Sub{}
	linked(Group{
		other: &sub
	})
	println(sub.n)
	boxed := Touchable(g)
	boxed.touch()
	println('${boxed.count()} ${g.n}')
}
