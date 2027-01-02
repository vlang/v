// A `mut` argument where a reference is expected, `*t` of one, and `mut *p`.
struct Node {
mut:
	items []int
	k     int
	p     voidptr
}

struct Holder {
mut:
	node &Node
	n    int
}

fn (mut n Node) hold() Holder {
	return Holder{
		node: n
		n:    1
	}
}

fn (mut n Node) holder() &Holder {
	mut h := &Holder{
		n:    2
		node: unsafe { n }
	}
	n.k = 8
	return h
}

fn (mut n Node) add_to(mut all []&Node) {
	n.k++
	all << n
}

fn itself(mut n Node) &Node {
	n.k = 3
	return unsafe { n }
}

fn maybe(mut n Node) ?&Node {
	return unsafe { n }
}

fn copied(mut n Node) Node {
	mut c := *n
	c.k = 9
	c.items << 4
	n.k = 5
	return c
}

fn (mut n Node) converted() &Node {
	mut x := unsafe { &Node(n) }
	x.k = 20
	mut y := unsafe { &Node(voidptr(n)) }
	y.k++
	return y
}

fn missing(mut n Node) bool {
	n.p = voidptr(n)
	return isnil(n)
}

fn grow(mut n Node, times int) {
	if times == 0 {
		return
	}
	n.k++
	n.items << times
	grow(mut n, times - 1)
}

fn push(mut items []int) {
	items[0] = 5
	items << 7
}

fn push_all(items &[]int) {
	push(mut *items)
}

fn main() {
	mut a := Node{}
	mut h := a.hold()
	h.node.k = 4
	println('${h.node.k} ${a.k} ${h.n}')
	g := a.holder()
	println('${g.node.k} ${a.k} ${g.n}')
	mut all := []&Node{}
	a.add_to(mut all)
	a.add_to(mut all)
	a.k = 7
	println('${all[0].k} ${all[1].k}')
	r := itself(mut a)
	a.k = 8
	println(r.k)
	o := maybe(mut a) or { return }
	a.k = 11
	println(o.k)
	c := copied(mut a)
	println('${c.k} ${c.items.len} ${a.k} ${a.items.len}')
	v := a.converted()
	a.k++
	println('${v.k} ${a.k}')
	println('${missing(mut a)} ${a.p == voidptr(&a)}')
	mut p := &a
	grow(mut *p, 2)
	println('${a.k} ${a.items.len}')
	nodes := [&Node{}, &Node{}]
	j := 1
	grow(mut *nodes[j], 3)
	println('${nodes[0].k} ${nodes[1].k} ${nodes[1].items[0]}')
	holder := Holder{
		node: &Node{}
	}
	grow(mut *holder.node, 1)
	println(holder.node.k)
	mut items := [1, 2]
	push_all(&items)
	println('${items[0]} ${items[2]} ${items.len}')
}
