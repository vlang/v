struct Ast {
mut:
	nums []int
}

fn retained(n u8) &[]u8 {
	mut bytes := [n]
	p := unsafe { &[]u8(bytes) }
	bytes << u8(42)
	return p
}

fn table(from []int, len int) []int {
	mut t := []int{}
	unsafe {
		t.data = from.data
		t.len = len
		t.cap = len
	}
	return t
}

fn main() {
	first := retained(11)
	second := retained(22)
	println('${*first} ${*second}')
	mut source := [1, 2, 3, 4]
	mut view := table(source, 3)
	println('${view} ${view.len} ${view.cap} ${view.data == source.data}')
	view[0] = 9
	println(source)
	view << 7 // no room, so the elements are copied
	view[1] = 8
	println('${source} ${view}')
	mut part := table(source, 4)
	tail := unsafe { part[1..3] }
	println('${tail} ${part[2..].len}')
	part.trim(1)
	println('${part} ${part.len}')
	mut a := Ast{
		nums: []int{len: 3, cap: 8, init: index}
	}
	old := a.nums.cap
	unsafe {
		a.nums.cap = 4
	}
	a.nums << 5
	println('${old} ${a.nums.cap} ${a.nums}')
	a.nums << 6
	println(a.nums)
	mut list := [1, 2]
	p := unsafe { &[]int(list) }
	for i in 0 .. 3 {
		list << i
	}
	list[0] = 7
	println('${*p} ${p.len} ${list}')
	copied := list.clone()
	list = [3]
	println('${*p} ${copied}')
}
