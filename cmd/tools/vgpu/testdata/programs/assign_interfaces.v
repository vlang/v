interface Writer {
	get() int
mut:
	write(n int) int
}

struct Out {
mut:
	n int
}

fn (mut o Out) write(n int) int {
	o.n += n
	return o.n
}

fn (o &Out) get() int {
	return o.n
}

struct W {
mut:
	w Writer
}

fn main() {
	mut o := &Out{}
	mut x := Writer(o)
	println(x.write(5))
	println(o.n)
	mut w := W{
		w: o
	}
	println(w.w.write(5))
	println(o.n)
	mut v := Out{}
	mut y := Writer(v)
	println(y.write(5))
	println(v.n)
	println(y.get())
	mut z := y
	println(z.write(5))
	println(y.get())
	v.n = 40
	println(y.get())
	w = W{
		w: v
	}
	w.w.write(1)
	println('${v.n} ${w.w.get()}')
	mut a := [1]
	unsafe {
		a.flags |= .noslices
		a.flags.clear(.noslices | .noshrink)
	}
	_ := a.len
	b := [1]
	unsafe { a.flags.set(.noslices) }
	println(a.len + b.len)
	o.n = 100
	println(x.get())
}
