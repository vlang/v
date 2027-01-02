struct Box {
mut:
	items []int
	names []string
}

struct Outer {
mut:
	box Box
	by  map[string][]string
}

const order = [3, 1, 2]

fn take(xs []int) []int {
	mut ys := xs.clone()
	ys.sort()
	return ys
}

fn edit(mut xs []int) {
	xs.sort(a > b)
}

fn edit_box(mut o Outer) {
	o.box.items.sort()
	o.box.items.reverse_in_place()
	o.by['a'].sort()
	o.by.delete('b')
}

fn main() {
	a := [3, 1, 2]
	mut b := a.clone()
	b.sort()
	println(a.map(it.str()).join(',') + ' ' + b.map(it.str()).join(','))
	println(take(a).map(it.str()).join(',') + a.map(it.str()).join(','))
	mut by := map[string][]string{}
	by['a'] = ['z', 'y']
	by['b'] = ['z', 'y']
	mut o := Outer{
		box: Box{
			items: [9, 7, 8]
		}
		by:  by.move()
	}
	edit_box(mut o)
	println(o.box.items.map(it.str()).join(','))
	println(o.by['a'].join(','))
	println(o.by.keys().join(','))
	o.box.items.sort()
	println(o.box.items.map(it.str()).join(','))
	mut c := order.clone()
	c.sort(b < a)
	c[0] = 5
	println(c.map(it.str()).join(',') + order.map(it.str()).join(','))
	edit(mut b)
	println(b.map(it.str()).join(','))
	mut d := a[..2].clone()
	d.reverse_in_place()
	println(d.map(it.str()).join(',') + a.map(it.str()).join(','))
	mut s := o.by.clone()
	s.delete('a')
	println(s.len * 10 + o.by.len)
}
