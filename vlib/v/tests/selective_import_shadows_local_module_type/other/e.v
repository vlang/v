module other

import value as _ { Color, Item, Speaker, Wrap }

type WrapOr2 = Wrap[Item] | Wrap[int] | string

struct Anonymous2 {
mut:
	inner struct {
		item Item
	}
	deep  struct {
		nested struct {
			item  Item  = Item{
				k: 'deep'
			}
			color Color = .green
		}
	}
}

struct Embeds2 {
	Item
	Wrap[int]
	n int
}

interface Speaks2 {
	Speaker
	n int
}

struct Dog2 {
	n int
}

fn (d Dog2) speak() string {
	return 'woof'
}

fn take2(v struct { item Item }) string {
	return v.item.k
}

fn give2() struct { item Item } {
	return struct {
		item: Item{
			k: 'given'
		}
	}
}

fn zero_of2[T]() T {
	return $zero(T)
}

fn kind2[T](v T) string {
	$match T {
		Item { return 'item' }
		Wrap[int] { return 'wrap' }
		$else { return 'other' }
	}
}

pub fn show_zero2() string {
	a := $zero(Item)
	b := $new(Item)
	c := $zero(Wrap[int])
	return a.k + b.k + c.w.str() + zero_of2[Item]().k + keep($zero(Item)).k
}

pub fn show_match2() string {
	mut out := []string{}
	for v in [WrapOr2(Wrap[Item]{}), WrapOr2(Wrap[int]{
		w: 3
	}), WrapOr2('text')] {
		match v {
			Wrap[Item] { out << v.w.k }
			Wrap[int] { out << v.w.str() }
			string { out << v }
		}
	}
	color := Color.green
	out << match color {
		Color.red { 'r' }
		Color.green { 'g' }
	}
	out << kind2(Item{}) + kind2(Wrap[int]{}) + kind2(1)
	return out.join(' ')
}

pub fn show_anonymous2() string {
	mut a := Anonymous2{
		inner: struct {
			item: Item{}
		}
	}
	mut out := a.inner.item.k + a.deep.nested.item.k + a.deep.nested.color.str()
	a.inner = struct {
		item: Item{
			k: 'set'
		}
	}
	out += a.inner.item.k + give2().item.k
	return out + take2(struct {
		item: Item{}
	})
}

pub fn show_interface2() string {
	s := Speaks2(Dog2{1})
	return s.speak() + s.n.str()
}

pub fn show_embedded2() string {
	return Embeds2{}.str()
}

pub fn show_pointers2() string {
	a := &Wrap[int]{
		w: 2
	}
	b := unsafe { &Wrap[int](voidptr(a)) }
	return b.w.str() + dump(Item{}).k
}
