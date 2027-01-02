struct Pt {
	x int
	y string
}

struct Mm {
mut:
	a map[string]int
	b map[int]Pt
}

struct Opt {
	a ?int
	b ?string
	c ?Pt
}

type Val = int | string | []Val | Node

struct Node {
	v []Val
	m map[string]Val
	r &Pt = unsafe { nil }
}

struct Ff {
	a map[string][]f64
	b [3]int
	c [2]Pt
}

struct Ll {
	next &Ll = unsafe { nil }
	n    int
}

fn main() {
	mut a := Mm{
		a: {
			'x': 1
			'y': 2
		}
		b: {
			1: Pt{1, 'a'}
		}
	}
	mut b := Mm{
		a: {
			'y': 2
			'x': 1
		}
		b: {
			1: Pt{1, 'a'}
		}
	}
	println(a == b)
	b.b[1] = Pt{1, 'b'}
	println(a == b)
	println(a != b)
	println({
		'x': 1
	} == {
		'x': 1
		'y': 2
	})
	m := {
		'a': [1, 2]
	}
	n := {
		'a': [1, 2]
	}
	println(m == n)
	println(Opt{} == Opt{})
	println(Opt{ a: 1 } == Opt{})
	println(Opt{ a: 1, b: 'x' } == Opt{ a: 1, b: 'x' })
	println(Opt{ a: 1, b: 'x' } == Opt{ a: 2, b: 'x' })
	println(Opt{ c: Pt{1, 'a'} } == Opt{ c: Pt{1, 'a'} })
	println(Opt{ c: Pt{1, 'a'} } == Opt{ c: Pt{1, 'b'} })
	p := Pt{1, 'a'}
	q := Pt{1, 'a'}
	v := Val([Val(1), Val('a'), Val(Node{
		v: [Val(2)]
		m: {
			'k': Val(3)
		}
	})])
	w := Val([Val(1), Val('a'), Val(Node{
		v: [Val(2)]
		m: {
			'k': Val(3)
		}
	})])
	z := Val([Val(1), Val('a'), Val(Node{
		v: [Val(2)]
		m: {
			'k': Val(4)
		}
	})])
	println(v == w)
	println(v == z)
	println(Node{ r: &p } == Node{ r: &q })
	println(Ff{
		a: {
			'a': [1.0]
		}
	} == Ff{
		a: {
			'a': [1.0]
		}
	})
	l1 := &Ll{ n: 1 }
	l2 := &Ll{ n: 1 }
	println(Ll{ next: l1 } == Ll{ next: l2 })
	println(Ll{ next: l1, n: 2 } == Ll{ next: l1, n: 2 })
}
