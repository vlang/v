module other

import value { Box, Color, Either, Item, Num, Options, Shape, Skip }

struct W {
	w int
	b Item
}

struct G[T] {
	b T
}

struct Mixed[T] {
	v T
	i Item
}

struct E {
	Item
	w int
}

struct Fields {
	o     ?Item
	list  []Item
	named map[string]Item
	call  fn (Item) Item = keep
	color Color          = .green
	item  Item           = Item{
		k: 'default'
	}
}

struct Square {}

fn (s Square) side() string {
	return 'imported'
}

@[Skip]
struct Marked {
	a int @[Skip]
}

const imported_item = Item{}

const imported_color = Color.green

fn keep(i Item) Item {
	return i
}

fn first_text(items ...Item) string {
	return items[0].k + items.len.str()
}

fn option_text(options Options) string {
	return options.name
}

fn same[T](v T) T {
	return v
}

fn make_imported_pair() (Item, int) {
	return Item{}, 1
}

fn make_imported_color() (Color, int) {
	return Color.green, 1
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

pub fn show_generic_field() string {
	g := Mixed[int]{
		v: 1
		i: Item{
			k: 'g'
		}
	}
	return g.i.k + g.v.str() + Mixed[string]{}.i.k
}

pub fn show_embed() string {
	e := E{
		w:    1
		Item: Item{
			k: 'imported'
		}
	}
	return e.k + e.Item.k + e.loud()
}

pub fn show_variadic() string {
	return first_text(Item{}, Item{}) + first_text(...[Item{
		k: 'spread'
	}])
}

pub fn show_option() string {
	mut w := Fields{}
	mut out := (w.o or {
		Item{
			k: 'none'
		}
	}).k
	w = Fields{
		o: Item{}
	}
	if x := w.o {
		out += x.k
	}
	return out + w.item.k + w.color.str() + w.call(Item{
		k: 'called'
	}).k
}

pub fn show_arrays() string {
	fixed := [2]Item{}
	sized := []Item{len: 2}
	filled := []Item{len: 2, init: Item{
		k: 'init${index}'
	}}
	named := map[string]Item{}
	return fixed[1].k + sized[1].k + filled[1].k + named['x'].k
}

pub fn show_alias() string {
	n := Num('q')
	return n + n.len.str()
}

pub fn show_enum(color Color) string {
	c := Color.green
	mut out := c.str() + int(c).str() + imported_color.str()
	match color {
		Color.red { out += 'matched' }
		.green { out += 'other' }
	}
	from := Color.from('green') or { Color.red }
	return out + from.str()
}

pub fn show_red() string {
	return show_enum(.red)
}

pub fn show_static_method() string {
	make := Item.make
	return Item.make().k + make().loud() + imported_item.k
}

pub fn show_types() string {
	mut out := []string{}
	for either in [Either(Item{}), Either('text')] {
		match either {
			Item { out << either.k }
			string { out << either }
		}
		if either is Item {
			out << (either as Item).k
		}
	}
	$for field in Item.fields {
		out << field.name + (field.typ == typeof[string]().idx).str()
	}
	out << kind_of(Item{}) + kind_of(1)
	out << (sizeof(Item) == sizeof(string)).str()
	out << option_text() + option_text(name: 'x')
	out << Box[int]{
		v: 1
	}.name
	shape := Shape(Square{})
	out << shape.side()
	out << '${Item{}.k} ${same[Item](Item{}).k} ${same(Color.green)}'
	return out.join(' ')
}

fn kind_of[T](v T) string {
	$if T is Item {
		return 'item'
	} $else {
		return 'no item'
	}
}

pub fn show_attributes() string {
	mut out := ''
	$for attr in Marked.attributes {
		out += attr.name
	}
	return out
}

// The functions of a.v that this calls return its own types.
pub fn show_types_of_other_file() string {
	mut out := []string{}
	a, b := make_pair()
	out << (a.k + b).str()
	color, _ := make_color()
	out << color.str()
	c, d := make_result(true) or { panic(err) }
	out << (c.k + d).str()
	e, g := make_option(true) or { panic('none') }
	out << (e.k + g).str()
	if h, i := make_option(true) {
		out << (h.k + i).str()
	}
	reference, list := make_references()
	out << (reference.k + list[0].k).str()
	number, one := make_alias()
	out << (number + one).str()
	optional, mapped, fixed := make_nested()
	out << ((optional or { panic('none') }).k + mapped['a'][0].k + fixed[1].k).str()
	channel, _ := make_channel()
	received := <-channel
	out << received.k.str()
	callback, _ := make_callback()
	out << callback(a).k.str()
	plain := make_plain_callback()
	j, k := plain(a)
	out << (j.k + k).str()
	box, _ := make_box()
	out << (box.v.k + box.name).str()
	either, _ := make_either()
	out << either.type_name()
	out << sum_items(a, c).str()
	out << sum_items(...many_items()).str()
	l, m := pair_of(Item{})
	out << l.k + m.k.str()
	holder := Holder{}
	n, o := holder.tuple()
	out << (n.k + o + holder.k).str()
	out << (local_item.k + local_items[0].k).str()
	return out.join(' ')
}
