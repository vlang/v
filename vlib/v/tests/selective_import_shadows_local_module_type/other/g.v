module other

import value { Color, Item, Renamed, Wrap }

// Constants that this file declares for the selected names. The type of `value` has a `size` itself.
const Item.own_size = 7
const Item.named_size = Item.size + 1
const Color.favorite = Color.red

const from_type_constant = Item.max + 1

struct Sized {
	lengths [Item.size]int
	extra   [Item.own_size]int
	max     int   = Item.max
	color   Color = Color.best
	item    Item  = Item.first
}

struct SizedGeneric[T] {
	values [Item.size]T
}

fn make_sized() ([Item.size]int, Item, Color) {
	return [Item.size]int{}, Item.first, Color.best
}

fn max_of[T]() int {
	return T.max
}

pub fn show_type_constants() string {
	sized := Sized{}
	mut out := []string{}
	out << '${Item.max} ${Item.size} ${Color.best} ${Wrap.cap} ${Renamed.limit} ${Renamed.max}'
	out << '${sized.lengths.len} ${sized.extra.len} ${sized.max} ${sized.color} ${sized.item.k}'
	out << '${SizedGeneric[string]{}.values.len} ${from_type_constant} ${max_of[Item]()}'
	lengths, item, color := make_sized()
	out << '${lengths.len} ${item.k} ${color}'
	out << match 3 {
		Item.max { 'max' }
		else { 'other' }
	}
	out << match color {
		Color.best { 'best' }
		else { 'other' }
	}
	out << [1, 2].map(it + Item.max).str() + [Item.size]int{init: Item.max}.str()
	return out.join(' ')
}

pub fn show_own_type_constants() string {
	lengths := [Item.own_size]int{}
	return '${Item.own_size} ${Item.named_size} ${Color.favorite} ${lengths.len}'
}
