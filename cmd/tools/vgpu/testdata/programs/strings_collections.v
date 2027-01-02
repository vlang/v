struct Item {
	name string
	size int
	rank f64
}

fn by_size(a &Item, b &Item) int {
	return a.size - b.size
}

fn main() {
	mut items := [Item{'d', 4, 1.5}, Item{'b', 2, 0.5}, Item{'c', 4, 9.0}, Item{'a', 1, 2.0},
		Item{'e', 2, 1.0}]
	items.sort(a.size < b.size)
	println(items.map(it.name).join(','))
	items.sort(a.size > b.size)
	println(items.map(it.name).join(','))
	items.sort(a.rank < b.rank)
	println(items.map(it.name).join(','))
	items.sort(a.name < b.name)
	println(items.map(it.name).join(','))
	items.sort_with_compare(by_size)
	println(items.map(it.name).join(','))
	mut words := ['pear', 'fig', 'apple', 'kiwi', 'banana', 'fig']
	words.sort()
	println(words.join(','))
	words.sort(a.len < b.len)
	println(words.join(','))
	words.sort(a > b)
	println(words.join(','))
	words.sort(a[1] < b[1])
	println(words.join(','))
	println(words.sorted().join(',') + words.sorted(a.len > b.len).join(','))
	println(words.join(','))
	mut nums := []int{}
	mut seed := 7
	for _ in 0 .. 50 {
		seed = (seed * 7919 + 13) % 1009
		nums << seed - 500
	}
	nums.sort()
	println(nums.map(it.str()).join(' '))
	nums.sort(a.str() < b.str())
	println(nums.map(it.str()).join(' '))
	nums.sort(b < a)
	println(nums.map(it.str()).join(' '))
	mut big := [u64(18446744073709551615), u64(1), u64(5)]
	big.sort()
	println(big.map(it.str()).join(' '))
	mut fl := [2.5, -1.0, 9.0]
	fl.sort()
	println(fl[0] + fl[1] * 10 + fl[2] * 100)
	println(nums.index(nums[3]))
	println(nums.index(7777))
	println([1, 2, 1].last_index(1))
	println([1, 2, 1].last_index(5))
	println([1, 2, 1].contains(2))
	println(words.contains('kiwi'))
	println(words.contains('kiw'))
	println([`a`, `b`].contains(`b`))
	println([1, 2].repeat(3).map(it.str()).join(''))
	println([1, 2].repeat(0).len)
	nums.reverse_in_place()
	println(nums.map(it.str()).join(' '))
	nums.ensure_cap(100)
	mut m := map[string]int{}
	m['x'] = 3
	m['y'] = 4
	m['a'] = 5
	m.reserve(20)
	println(m.values().map(it.str()).join(','))
	mut n := m.move()
	println(m.len * 10 + n.len)
	m['q'] = 1
	println(m.len * 10 + n.len)
	n.delete('y')
	println(n.keys().join(','))
	println((3 > 2).str() + (3 < 2).str())
	println(items.sorted_with_compare(by_size).map(it.name).join(','))
	println(items.map(it.name).join(','))
	unsafe {
		words.free()
		n.free()
	}
}
