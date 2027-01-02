struct Item {
mut:
	n int
}

struct Holder {
mut:
	p    voidptr
	list []int
	item &Item = unsafe { nil }
}

type Value = Item | int
type Id = u32

fn C.strlen(&char) usize
fn C.waitpid(i32, &i32, i32) i32

fn by_id(a &Id, b &Id) int { return int(*b) - int(*a) }

fn by_float(a &f64, b &f64) int {
	return if *a < *b {
		-1
	} else if *a > *b {
		1
	} else {
		0
	}
}

fn by_item(a &Item, b &Item) int { return a.n - b.n }

fn by_link(a &&Item, b &&Item) int { return (*a).n - (*b).n }

fn number(v Value) int {
	return match v {
		Item { v.n }
		int { v }
	}
}

fn by_value(a &Value, b &Value) int { return number(*a) - number(*b) }

fn grow(mut item Item) { item.n++ }

fn add(mut list []int) {
	list << 7
	list[0] = 9
}

fn add_at(p voidptr) {
	mut list := unsafe { &[]int(p) }
	add(mut *list)
}

fn address(p &Item) voidptr { return p }

fn main() {
	mut ids := [Id(3), 1, 2]
	ids.sort_with_compare(by_id)
	println('${ids[0]} ${ids[2]}')
	mut floats := [3.5, -1.0, 200.0]
	floats.sort_with_compare(by_float)
	println(floats[0])
	mut items := [Item{3}, Item{1}, Item{2}]
	items.sort_with_compare(by_item)
	println(items[0].n * 10 + items[2].n)
	mut links := [&Item{3}, &Item{1}]
	links.sort_with_compare(by_link)
	println(links[0].n)
	mut values := [Value(3), Item{1}, 2]
	values.sort_with_compare(by_value)
	println(number(values[0]) * 10 + number(values[2]))

	s := 'hello'
	bytes := voidptr(s.str)
	println(C.strlen(s.str))
	println(C.strlen(bytes))
	mut status := i32(0)
	println(C.waitpid(-5, &status, 1))
	println(C.waitpid(-5, 0, 1))

	mut item := Item{1}
	mut h := Holder{ item: &item }
	h.p = &item
	println(h.p == address(&item))
	h.p = s.str
	println(h.p == bytes)
	grow(mut *h.item)
	mut q := &item
	old := item
	grow(mut *q)
	println(item.n * 10 + old.n)
	add(mut h.list)
	mut list := [1, 2]
	add_at(&list)
	println(list[0] * 10 + list.len)
}
