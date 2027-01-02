struct Holder {
	value ?int
	names map[string]string
}

fn one(n int) !int {
	if n == 0 {
		return error('zero')
	}
	return n
}

fn two(n int) !(int, string) {
	if n == 0 {
		return error('zero two')
	}
	return n, 'x'
}

fn option(n int) ?int {
	if n == 0 {
		return none
	}
	return n
}

fn add_one(v ?int) ?int {
	w := v?
	return w + 1
}

fn text_len(v ?string) ?int {
	println(v?)
	return v?.len
}

fn (h Holder) next() ?int {
	return h.value? + 1
}

fn (h Holder) name(key string) !string {
	return h.names[key]! + '!'
}

fn nothing(n int) ! {
	defer {
		println('nothing ends')
	}
	items := [1, 2]
	println(items[n]!)
	println('abc'[n + 1]!)
}

fn main() {
	println(one(1)!)
	one(2)!
	x := one(3)! + one(4)!
	println(x)
	a, b := two(5)!
	println('${a} ${b}')
	nothing(0)!
	nothing(1)!
	nothing(2) or { println('${err} ${err.code()}') }
	println(option(6)?)
	v := option(7)
	println(v?)
	println(add_one(v) or { -1 })
	println(add_one(none) or { -1 })
	println(text_len('text') or { -1 })
	println(text_len(none) or { -1 })
	holder := Holder{
		value: 4
		names: {
			'a': 'one'
		}
	}
	println(holder.next() or { -1 })
	println(Holder{}.next() or { -1 })
	println(holder.name('a')!)
	println(holder.name('b') or { '${err} ${err.code()}' })
	println(holder.names['a']!)
	call := fn () int {
		return one(8)!
	}
	println(call())
}
