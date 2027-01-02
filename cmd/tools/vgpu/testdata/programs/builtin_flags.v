module main

@[flag]
enum Access {
	read
	write
	exec
}

struct Box {
mut:
	a Access
	n int
}

fn get(n int) Access {
	return if n == 0 { Access.read } else { Access.read | .write }
}

fn noisy(n int) Access {
	println('noisy ${n}')
	return get(n)
}

fn twice(a Access) bool {
	return a.has(.write) && a.all(.read | .write)
}

fn show(a Access) {
	println(a.has(.read))
	println(a.has(.write))
	println(a.has(.exec))
	println(a.is_empty())
}

fn main() {
	mut a := Access.read
	mut b := Box{
		a: .write
	}
	println(a.has(.read | .write))
	println(a.all(.read | .write))
	println(a.all(Access.read))
	println(!a.has(.exec) && a.has(.read))
	println(noisy(0).has(noisy(1)))
	println(get(0).has(.write) || get(1).has(.write))
	println(twice(a))
	a.set(.write | .exec)
	println(twice(a))
	show(a)
	a.clear(.read)
	show(a)
	a.toggle(.exec | .read)
	show(a)
	b.a.set(.read)
	show(b.a)
	b.a.clear(.write | .exec)
	show(b.a)
	b.a.toggle(.read | .write)
	show(b.a)
	a.set_all()
	show(a)
	a.clear_all()
	show(a)
	a.set(get(1))
	show(a)
	x := if b.a.has(.write) { 1 } else { 2 }
	println(x)
	println(b.n)
}
