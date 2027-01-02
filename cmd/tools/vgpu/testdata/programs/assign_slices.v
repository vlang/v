struct Buffer {
mut:
	data [4]int
	list []int
}

fn cmp(x &int, y &int) int { return *y - *x }

fn fill(mut a []int) {
	for i in 0 .. a.len { a[i] = 9 }
}

fn main() {
	mut d := [4, 3, 2, 1]
	d[..3].sort()
	println(d)
	d[1..].reverse_in_place()
	println(d)
	d[..].sort_with_compare(cmp)
	println(d)
	d[1..3].sort(a > b)
	println(d)
	mut a := [4, 3, 2, 1]!
	a[..3].sort()
	println(a)
	a[1..].reverse_in_place()
	println(a)
	a[..].sort_with_compare(cmp)
	println(a)
	fill(mut a[1..2])
	println(a)
	mut b := Buffer{ data: [3, 1, 2, 0]!, list: [3, 1, 2, 0] }
	b.data[..3].sort()
	println(b.data)
	b.list[..3].sort()
	println(b.list)
	fill(mut b.list[2..])
	println(b.list)
	fill(mut b.data[2..])
	println(b.data)
	mut n := [[3, 2, 1], [5, 4]]
	n[0][1..].sort()
	println(n)
	n[1].reverse_in_place()
	println(n)
	mut s := ['c', 'b', 'a']
	s[1..].sort()
	println(s)
	s[..2].reverse_in_place()
	println(s)
}
