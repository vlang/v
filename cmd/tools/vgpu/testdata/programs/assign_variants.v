// Lists of variants, references that walk a tree, references in maps, unsafe calls and literals.
type Tree = Leaf | Name | Pair

struct Leaf {
	n int
}

struct Name {
	name string
	base &Tree
}

struct Pair {
	base &Tree
}

struct Entry {
mut:
	values map[string]int
	n      int
}

enum Kind {
	first
	second
	third
}

fn strip(t &Tree) Tree {
	mut cur := t
	for {
		match cur {
			Name, Pair { cur = cur.base }
			else { return cur }
		}
	}
	return *t
}

fn unwrap(t &Tree) Tree {
	mut clean := t
	for clean is Pair {
		clean = clean.base
	}
	return clean
}

fn text(t Tree) string {
	return match t {
		Leaf { 'leaf ${t.n}' }
		Name { 'name ${t.name}' }
		Pair { 'pair' }
	}
}

fn lists(t Tree, r &Tree) int {
	mut bits := 0
	if t in [Leaf, Pair] {
		bits += 1
	}
	if t !in [
		Name,
		Pair,
	] {
		bits += 2
	}
	if r in [Leaf, Name] && bits >= 0 {
		bits += 4
	}
	if *r !in [Leaf] {
		bits += 8
	}
	return bits
}

@[unsafe]
fn first_byte(p &u8, again bool) int {
	if again {
		return first_byte(p, false)
	}
	return unsafe { int(p[0]) }
}

fn clear(mut entries map[u32]&Entry) {
	for id, _ in entries {
		unsafe { entries[id].values.free() }
	}
}

fn kinds() []Kind {
	return [.first, .third]
}

fn emit(x u32) {
	println(x)
}

fn main() {
	leaf := &Tree(Leaf{3})
	pair := &Tree(Pair{leaf})
	name := &Tree(Name{'x', pair})
	println(text(strip(name)))
	println(text(strip(leaf)))
	println(text(unwrap(pair)))
	println(text(unwrap(name)))
	println('${lists(leaf, name)} ${lists(name, pair)} ${lists(pair, leaf)}')
	letter := 'a'
	println(unsafe { first_byte(letter.str, true) })
	mut entries := {
		u32(1): &Entry{
			n: 5
		}
	}
	unsafe {
		entries[1].values['a'] = 2
		entries[1].n++
	}
	println(unsafe { entries[1].values.len })
	clear(mut entries)
	println(unsafe { entries[1].n })
	println(isnil(unsafe { entries[7] }))
	println(kinds()[1] == .third)
	emit(0x3ce06800 | (5 << 16) | (1 << 5) | 17)
	emit((1 << 31) >> 4)
	emit((20 / 7) ^ 0xff)
	small := u8(1)
	println(small + (255 | 256))
	println(small | (1 << 3))
	f := f32(1.5)
	d := 2.5
	println(unsafe { *(&u32(&f)) })
	println(unsafe { *(&u64(&d)) })
	numbers := [u32(5), 6, 7]
	p := unsafe { voidptr(&numbers[0]) }
	println(unsafe { *(&(&u32(p))[2]) })
}
