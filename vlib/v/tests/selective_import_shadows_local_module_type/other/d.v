module other

import value { Color, Item, Speaker, Wrap }

type WrapOr = Wrap[Item] | Wrap[int] | string

struct Anonymous {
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

struct Embeds {
	Item
	Wrap[int]
	n int
}

interface Speaks {
	Speaker
	n int
}

struct Dog {
	n int
}

fn (d Dog) speak() string {
	return 'woof'
}

fn take(v struct { item Item }) string {
	return v.item.k
}

fn give() struct { item Item } {
	return struct {
		item: Item{
			k: 'given'
		}
	}
}

fn zero_of[T]() T {
	return $zero(T)
}

fn kind[T](v T) string {
	$match T {
		Item { return 'item' }
		Wrap[int] { return 'wrap' }
		$else { return 'other' }
	}
}

pub fn show_zero() string {
	a := $zero(Item)
	b := $new(Item)
	c := $zero(Wrap[int])
	return a.k + b.k + c.w.str() + zero_of[Item]().k + keep($zero(Item)).k
}

pub fn show_match() string {
	mut out := []string{}
	for v in [WrapOr(Wrap[Item]{}), WrapOr(Wrap[int]{
		w: 3
	}), WrapOr('text')] {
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
	out << kind(Item{}) + kind(Wrap[int]{}) + kind(1)
	return out.join(' ')
}

pub fn show_anonymous() string {
	mut a := Anonymous{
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
	out += a.inner.item.k + give().item.k
	return out + take(struct {
		item: Item{}
	})
}

pub fn show_interface() string {
	s := Speaks(Dog{1})
	return s.speak() + s.n.str()
}

pub fn show_embedded() string {
	return Embeds{}.str()
}

pub fn show_pointers() string {
	a := &Wrap[int]{
		w: 2
	}
	b := unsafe { &Wrap[int](voidptr(a)) }
	return b.w.str() + dump(Item{}).k
}

fn Item.parse[T](_ T) int {
	return 4
}

fn Item.extra() string {
	return 'extra'
}

pub fn show_own_static_methods() string {
	extra := Item.extra
	return Item.parse('abc').str() + Item.extra() + extra() + Item.make().k
}

fn Item.named(text string) string {
	return 'other ${text}'
}

fn Wrap.label() string {
	return 'label'
}

pub fn show_static_methods_of_both() string {
	named := Item.named
	return Item.named('d') + ' ' + named('d') + ' ' + Wrap.label()
}
