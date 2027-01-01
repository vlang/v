module other

import value { Item }

struct W {
	w int
	b Item
}

struct G[T] {
	b T
}

struct E {
	Item
	w int
}

pub fn show() (string, string, bool) {
	x := W{
		w: 1
		b: Item{
			k: 'imported'
		}
	}
	return x.b.k, x.b.k + '!', x.b.k == 'imported'
}

pub fn show_generic() string {
	g := G[Item]{
		b: Item{
			k: 'imported'
		}
	}
	return g.b.k
}

pub fn show_embed() string {
	e := E{
		w:    1
		Item: Item{
			k: 'imported'
		}
	}
	return e.k
}
