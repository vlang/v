@[has_globals]
module main

struct Leaf {
mut:
	x    int
	f    f64
	s    string
	b    u8
	tab  [3]int
	grid [2][2]int
}

struct Mid {
mut:
	leaf  Leaf
	ref   &Leaf = unsafe { nil }
	list  []Leaf
	refs  []&Leaf
	nums  []int
	bytes []u8
	byid  map[int]Leaf
	count map[string]int
	rows  map[string][]int
	grid  [][]int
}

struct Top {
mut:
	mid  Mid
	ptr  &Mid
	mids []Mid
}

struct Base {
mut:
	n int
}

struct Outer {
	Base
mut:
	items []Base
}

__global counter = 3
__global table [4]int
__global shared_top Base

fn say(text string, n int) int {
	println(text)
	return n
}

fn key(text string) string {
	println(text)
	return text
}

fn new_top() Top {
	return Top{
		mid:  Mid{
			ref:   &Leaf{}
			list:  [Leaf{}, Leaf{
				x: 2
			}]
			refs:  [&Leaf{}]
			nums:  [1, 2, 3]
			bytes: [u8(250), 2]
			grid:  [[1], [2, 3]]
		}
		ptr:  &Mid{
			ref: &Leaf{}
		}
		mids: [Mid{
			ref: &Leaf{}
		}]
	}
}

fn (mut l Leaf) add(n int) int {
	l.x += n
	l.tab[1] = l.x
	return l.x
}

fn (mut m Mid) push(n int) {
	m.nums << n
	m.leaf.x++
}

fn chains(mut t Top) {
	t.mid.leaf.x = 5
	t.mid.leaf.x += 2
	t.mid.leaf.x *= 3
	t.mid.leaf.f = 1.5
	t.mid.leaf.f /= 2
	t.mid.leaf.f += 1
	t.mid.leaf.s = 'a'
	t.mid.leaf.s += 'b'
	t.mid.leaf.b--
	t.mid.ref.x = 9
	t.mid.ref.x %= 5
	t.ptr.leaf.x = 11
	t.ptr.ref.x = 12
	t.mid.list[1].x <<= 3
	t.mid.list[0] = Leaf{
		x: 77
	}
	t.mid.refs[0].x ^= 6
	t.mids[0].leaf.tab[2] = 8
	t.mids[0].leaf.grid[1][0] += 4
	t.mid.bytes[0] += 10
	t.mid.nums[1]++
	t.mid.nums[2] |= 12
	t.mid.nums << 4
	t.mid.nums << [5, 6]
	t.mid.grid[0] << 8
	t.mid.grid[1][1] -= 30
	t.mid.byid[3].x = 4
	t.mid.byid[3].x++
	t.mid.count['a']++
	t.mid.count['a'] += 4
	t.mid.count['b'] -= 1
	t.mid.rows['r'] << 1
	t.mid.rows['r'] << [2, 3]
	t.mid.rows['r'][1] *= 9
}

fn show(t Top) {
	println('${t.mid.leaf.x} ${t.mid.leaf.s} ${t.mid.leaf.b} ${t.mid.ref.x} ${t.ptr.leaf.x}')
	println(t.mid.leaf.f)
	println('${t.ptr.ref.x} ${t.mid.list[1].x} ${t.mid.list[0].x} ${t.mid.refs[0].x}')
	println('${t.mids[0].leaf.tab[2]} ${t.mids[0].leaf.grid[1][0]} ${t.mid.bytes[0]}')
	for n in t.mid.nums {
		println(n)
	}
	println('${t.mid.grid[0].len} ${t.mid.grid[1][1]} ${t.mid.byid[3].x} ${t.mid.byid.len}')
	println('${t.mid.count['a']} ${t.mid.count['b']} ${t.mid.rows['r'].len} ${t.mid.rows['r'][1]}')
}

fn order() {
	mut t := new_top()
	t.mid.nums[say('index', 0)] = say('value', 4)
	t.mid.list[say('index', 0)].x = say('value', 4)
	t.mid.list[say('index', 0)].x += say('value', 4)
	t.mid.list[0].tab[say('inner', 1)] = 4
	t.mid.nums[say('index', 0)] -= say('value', 9)
	t.mid.count[key('key')] = say('value', 4)
	t.mid.count[key('key')] += say('value', 4)
	t.mid.byid[say('key', 1)].x = say('value', 4)
	t.mid.byid[say('key', 1)].x += say('value', 4)
	t.mid.rows[key('key')] << say('value', 4)
	t.mid.grid[say('index', 1)] << say('value', 4)
	t.mid.grid[say('index', 1)][say('inner', 2)] *= say('value', 4)
	println('${t.mid.nums[0]} ${t.mid.list[0].x} ${t.mid.list[0].tab[1]} ${t.mid.count['key']}')
	println('${t.mid.byid[1].x} ${t.mid.rows['key'].len} ${t.mid.grid[1][2]}')
	t.mid.list[say('a', 1)].x, t.mid.nums[say('b', 2)] = say('c', 3), say('d', 9)
	t.mid.nums[0], t.mid.nums[1] = t.mid.nums[1], t.mid.nums[0]
	mut i := 0
	i, t.mid.nums[i] = 1, 7
	println('${t.mid.list[1].x} ${t.mid.nums[0]} ${t.mid.nums[1]} ${t.mid.nums[2]} ${i}')
}

fn find(n int) ?int {
	if n < 0 {
		return none
	}
	return n * 2
}

fn pair(n int) (int, string) {
	return n, 'p${n}'
}

fn blocks(mut t Top) {
	for n in [-1, 3, -2] {
		t.mid.nums[say('index', 1)] = find(n) or {
			println('none')
			if n == -2 {
				continue
			}
			mut total := 0
			for k in 0 .. 4 {
				total += find(k - 1) or { continue }
			}
			total
		}
		t.mid.leaf.x += find(n) or {
			println('again')
			mut k := 50
			k++
			k
		}
		println('${t.mid.nums[1]} ${t.mid.leaf.x}')
	}
	t.mid.leaf.x, t.mid.leaf.s = pair(6)
	t.mid.nums[0], _ = pair(8)
	println('${t.mid.leaf.x} ${t.mid.leaf.s} ${t.mid.nums[0]}')
}

fn methods(mut t Top) {
	println(t.mid.leaf.add(3))
	println(t.mid.list[say('index', 1)].add(t.mid.list[1].add(1)))
	t.mids[0].push(4)
	t.mid.byid[9].add(2)
	t.mid.nums.insert(1, 40)
	t.mid.nums.prepend([7, 8])
	t.mid.nums.delete(0)
	t.mid.grid[0].insert(0, 3)
	last := t.mid.nums.pop() + t.mid.grid[1].pop()
	t.mid.nums.delete_last()
	t.mid.rows['r'].clear()
	t.mid.count.delete('a')
	println('${t.mids[0].nums[0]} ${t.mids[0].leaf.x} ${t.mid.byid[9].x} ${t.mid.byid[9].tab[1]}')
	println('${last} ${t.mid.nums.len} ${t.mid.nums[1]} ${t.mid.grid[0][0]} ${t.mid.grid[1].len}')
	println('${t.mid.rows['r'].len} ${t.mid.count.len} ${t.mid.leaf.tab[1]}')
}

// A value has storage of its own, including its nested records and fixed arrays.
fn copies() {
	mut a := new_top()
	mut b := a
	b.mid.leaf.x = 1
	b.mid.leaf.tab[0] = 2
	b.mid.leaf.grid[1][1] = 3
	println('${a.mid.leaf.x} ${a.mid.leaf.tab[0]} ${a.mid.leaf.grid[1][1]}')
	leaf := b.mid.leaf
	b.mid.leaf.tab[0] = 5
	println('${leaf.tab[0]} ${b.mid.leaf.tab[0]} ${b.mid.leaf.grid[1][1]}')
	mut row := b.mid.leaf.tab
	row[0]++
	println('${row[0]} ${b.mid.leaf.tab[0]}')
	old := a.mid.list[1]
	a.mid.list[1].x = 99
	println('${old.x} ${a.mid.list[1].x}')
}

fn pointers() {
	mut leaf := &Leaf{
		x: 1
	}
	unsafe {
		*leaf = Leaf{
			x: 8
			s: 'whole'
		}
	}
	other := leaf
	(*leaf).x *= 2
	println('${other.x} ${other.s}')
}

fn integers() {
	mut a := i8(100)
	a += 100
	mut b := u8(200)
	b *= 2
	mut c := u16(200)
	c <<= 9
	mut d := u32(7)
	d -= 9
	mut e := i64(-9)
	e >>>= 1
	mut f := -9
	f >>= 1
	mut g := i8(-9)
	g >>>= 1
	mut h := i16(-7)
	h %= 4
	wide := i64(3)
	mut i := 2
	i *= wide
	i /= u8(4)
	mut r := `a`
	r += 2
	println('${a} ${b} ${c} ${d} ${e} ${f} ${g} ${h} ${i} ${r}')
	println(-9 >>> 60)
	mut x := f32(1.5)
	x *= 3
	x--
	println(x)
}

fn globals() {
	counter += 4
	counter *= 2
	table[2] = counter
	table[2]++
	shared_top.n = 3
	shared_top.n -= 5
	println('${counter} ${table[2]} ${shared_top.n}')
}

fn embedded() {
	mut o := Outer{}
	o.n = 3
	o.n *= 7
	o.Base.n++
	o.items << Base{
		n: o.n
	}
	p := o
	o.items[0].n--
	o.n = 0
	println('${o.n} ${p.n} ${o.items[0].n}')
}

fn main() {
	mut t := new_top()
	chains(mut t)
	show(t)
	order()
	blocks(mut t)
	methods(mut t)
	copies()
	pointers()
	integers()
	globals()
	embedded()
}
