// Arguments that refer to another object, closures that call themselves, copies of constant maps
// and loops up to the last value of an unsigned type.
@[heap]
struct Node {
mut:
	n    int
	kids []&Node
}

const defaults = {
	'home': 'root'
}

fn leaf(mut node Node) &Node {
	for {
		if node.kids.len == 0 {
			return node
		}
		node = node.kids[0]
	}
	return node
}

fn (mut node Node) descend() int {
	node.n += 10
	node = node.kids[0]
	node.n++
	return node.n
}

fn replace(mut node Node, other &Node) {
	node = Node{
		n: 7
	}
	node.n++
	node = other
	node.n++
}

fn settings() map[string]string {
	return defaults
}

fn snapshot(mut values []int) fn () int {
	return fn [values] () int {
		return values.len
	}
}

fn references() {
	mut c := &Node{
		n: 3
	}
	mut b := &Node{
		n:    2
		kids: [c]
	}
	mut a := &Node{
		n:    1
		kids: [b]
	}
	found := leaf(mut a)
	println('${found.n} ${a.n} ${a.kids.len}')
	println(a.descend())
	println('${a.n} ${b.n}')
	replace(mut a, c)
	println('${a.n} ${c.n}')
}

fn closures() {
	one := 1
	mut factorial := fn (n int) int {
		return 1
	}
	factorial = fn [one, factorial] (n int) int {
		if n <= 1 {
			return one
		}
		return n * factorial(n - 1)
	}
	println(factorial(5))
	mut values := [7]
	size := snapshot(mut values)
	values << 9
	println('${size()} ${values.len}')
	mut call := fn (f fn (int) string, n int) string {
		return f(n)
	}
	println(call(fn (n int) string {
		return 'n' + n.str()
	}, 8))
}

fn loops() {
	mut count := 0
	for i := u8(253); i <= u8(255); i++ {
		if i == 254 {
			continue
		}
		count++
	}
	println(count)
	last := u16(65535)
	for i := u16(65530); last >= i; i++ {
		count++
	}
	println(count)
	for i := u32(3); i >= 0; i-- {
		count++
	}
	for i := u64(3); 0 <= i; i-- {
		count++
	}
	println(count)
	outer: for j in 0 .. 2 {
		for i := usize(3); i >= 0; i-- {
			count++
			if i == 2 && j == 1 {
				continue outer
			}
		}
	}
	println(count)
}

fn main() {
	references()
	mut changed := settings()
	for _, mut value in changed {
		value = 'changed'
	}
	println('${changed['home']} ${defaults['home']} ${settings()['home']}')
	closures()
	loops()
}
