struct Key {
	id int
}

fn (a Key) == (b Key) bool {
	return a.id % 10 == b.id % 10
}

enum Kind {
	one
	two
}

struct Deep {
	a [][]int
	b map[string]map[int]string
	c []Kind
	k Key
	m map[int]Key
	e map[string]bool
}

struct Tree {
	name string
	kids []Tree
	keys ?Key
	num  ?int
	list ?[]int
	by   map[int]Tree
}

struct Cell {
mut:
	t Tree
	f f32
	b u8
	w []u16
	g []f32
}

fn tree(n int) Tree {
	return Tree{
		name: n.str()
		kids: [Tree{ name: 'k' }, Tree{ list: [1, n] }]
		by:   {
			3: Tree{ num: 15 }
		}
	}
}

fn main() {
	a := Deep{
		a: [[1], [2, 3]]
		b: {
			'x': {
				1: 'y'
			}
		}
		c: [Kind.one, .two]
		k: Key{1}
		m: {
			4: Key{11}
		}
		e: {
			't': true
		}
	}
	b := Deep{
		a: [[1], [2, 3]]
		b: {
			'x': {
				1: 'y'
			}
		}
		c: [Kind.one, .two]
		k: Key{11}
		m: {
			4: Key{1}
		}
		e: {
			't': true
		}
	}
	println(a == b)
	c := Deep{ ...b, a: [[1], [2, 4]] }
	println(a == c)
	d := Deep{
		...b
		b: {
			'x': {
				1: 'z'
			}
		}
	}
	println(a == d)
	println(a == Deep{
		...b
		m: {
			4: Key{2}
		}
	})
	println(a != Deep{
		...b
		e: {
			't': false
		}
	})
	println(tree(1) == tree(1))
	println(tree(1) == tree(2))
	println([tree(1)] == [tree(1)])
	println(tree(3) in [tree(1), tree(3)])
	println(tree(4) in [tree(1), tree(3)])
	println(Tree{ keys: Key{1} } == Tree{ keys: Key{21} })
	println(Tree{ keys: Key{1} } == Tree{})
	println(Tree{ num: 0 } == Tree{})
	println(Tree{ num: 2 } == Tree{ num: 2 })
	println(Tree{ list: [1] } == Tree{})
	x := Cell{ t: tree(1), f: 1.5, b: 3, w: [u16(1), 2], g: [f32(1.5)] }
	mut y := x
	println(x == y)
	y.b++
	println(x == y)
	y = x
	y.w = [u16(1), 3]
	println(x == y)
	p := &x
	q := &Cell{ ...x }
	println(p == q)
	mut m := {
		'a': tree(1)
	}
	n := m.clone()
	println(m == n)
	m['b'] = tree(2)
	println(m == n)
	m.delete('b')
	println(m == n)
	assert m == n
	empty := map[string]Tree{}
	println(empty == map[string]Tree{})
	println(empty == m)
}
