module other

import value { Color, Item, Renamed, Wrap }

type Boxed = Wrap[Item] | Wrap[int] | string

fn maybe_number() ?int {
	return 1
}

fn maybe_numbers() ?(int, int) {
	return 0, 1
}

// Each of these has a local variable with the name of the imported module.
pub fn show_hidden_module_name(form string) string {
	color := Color.green
	number := Boxed(Wrap[int]{
		w: 4
	})
	item := Boxed(Wrap[Item]{})
	mut out := []string{}
	if form == 'for' {
		for value in [1] {
			out << int(Color.green).str()
			out << (Color.from('red') or { Color.green }).str()
			out << Item.make().k + Item{}.k + typeof(Item{}).name
			out << keep($zero(Item)).k + [Item{}, Item{}].len.str()
			make := Item.make
			out << make().k + (color == Color.green).str() + (color in [Color.red]).str()
			match color {
				Color.red { out << 'r' }
				Color.green { out << 'g' }
			}
			match number {
				Wrap[int] { out << (number.w + value).str() }
				Wrap[Item], string { out << 'no number' }
			}
			match item {
				Wrap[Item] { out << item.w.k }
				else { out << 'no item' }
			}
			if number is Wrap[int] {
				out << number.w.str() + Wrap.of(value).w.str()
			}
		}
	}
	if form == 'for index' {
		for value, other in [1] {
			out << int(Color.green).str()
			out << (Color.from('red') or { Color.green }).str()
			out << Item.make().k + Item{}.k + typeof(Item{}).name
			out << keep($zero(Item)).k + [Item{}, Item{}].len.str()
			make := Item.make
			out << make().k + (color == Color.green).str() + (color in [Color.red]).str()
			match color {
				Color.red { out << 'r' }
				Color.green { out << 'g' }
			}
			match number {
				Wrap[int] { out << (number.w + (value + other)).str() }
				Wrap[Item], string { out << 'no number' }
			}
			match item {
				Wrap[Item] { out << item.w.k }
				else { out << 'no item' }
			}
			if number is Wrap[int] {
				out << number.w.str() + Wrap.of((value + other)).w.str()
			}
		}
	}
	if form == 'for value' {
		for _, value in {
			'a': 1
		} {
			out << int(Color.green).str()
			out << (Color.from('red') or { Color.green }).str()
			out << Item.make().k + Item{}.k + typeof(Item{}).name
			out << keep($zero(Item)).k + [Item{}, Item{}].len.str()
			make := Item.make
			out << make().k + (color == Color.green).str() + (color in [Color.red]).str()
			match color {
				Color.red { out << 'r' }
				Color.green { out << 'g' }
			}
			match number {
				Wrap[int] { out << (number.w + value).str() }
				Wrap[Item], string { out << 'no number' }
			}
			match item {
				Wrap[Item] { out << item.w.k }
				else { out << 'no item' }
			}
			if number is Wrap[int] {
				out << number.w.str() + Wrap.of(value).w.str()
			}
		}
	}
	if form == 'if' {
		if value := maybe_number() {
			out << int(Color.green).str()
			out << (Color.from('red') or { Color.green }).str()
			out << Item.make().k + Item{}.k + typeof(Item{}).name
			out << keep($zero(Item)).k + [Item{}, Item{}].len.str()
			make := Item.make
			out << make().k + (color == Color.green).str() + (color in [Color.red]).str()
			match color {
				Color.red { out << 'r' }
				Color.green { out << 'g' }
			}
			match number {
				Wrap[int] { out << (number.w + value).str() }
				Wrap[Item], string { out << 'no number' }
			}
			match item {
				Wrap[Item] { out << item.w.k }
				else { out << 'no item' }
			}
			if number is Wrap[int] {
				out << number.w.str() + Wrap.of(value).w.str()
			}
		}
	}
	if form == 'if several' {
		if value, other := maybe_numbers() {
			out << int(Color.green).str()
			out << (Color.from('red') or { Color.green }).str()
			out << Item.make().k + Item{}.k + typeof(Item{}).name
			out << keep($zero(Item)).k + [Item{}, Item{}].len.str()
			make := Item.make
			out << make().k + (color == Color.green).str() + (color in [Color.red]).str()
			match color {
				Color.red { out << 'r' }
				Color.green { out << 'g' }
			}
			match number {
				Wrap[int] { out << (number.w + (value + other)).str() }
				Wrap[Item], string { out << 'no number' }
			}
			match item {
				Wrap[Item] { out << item.w.k }
				else { out << 'no item' }
			}
			if number is Wrap[int] {
				out << number.w.str() + Wrap.of((value + other)).w.str()
			}
		}
	}
	if form == 'select' {
		numbers := chan int{cap: 1}
		numbers <- 1
		select {
			value := <-numbers {
				out << int(Color.green).str()
				out << (Color.from('red') or { Color.green }).str()
				out << Item.make().k + Item{}.k + typeof(Item{}).name
				out << keep($zero(Item)).k + [Item{}, Item{}].len.str()
				make := Item.make
				out << make().k + (color == Color.green).str() + (color in [Color.red]).str()
				match color {
					Color.red { out << 'r' }
					Color.green { out << 'g' }
				}
				match number {
					Wrap[int] { out << (number.w + value).str() }
					Wrap[Item], string { out << 'no number' }
				}
				match item {
					Wrap[Item] { out << item.w.k }
					else { out << 'no item' }
				}
				if number is Wrap[int] {
					out << number.w.str() + Wrap.of(value).w.str()
				}
			}
		}
	}
	return out.join(' ')
}

pub fn show_hidden_module_name_in_lambdas() string {
	numbers := [1, 0]
	mut out := []string{}
	out << numbers.any(|value| int(Color.green) == value).str()
	out << numbers.map(|value| (Color.from('green') or { Color.red }).str() + value.str())
	out << numbers.map(|value| Item.make().k + value.str())
	out << numbers.map(|value| typeof(Item{}).name + value.str())
	out << numbers.map(|value| Wrap[int]{ w: value }.w.str())
	out << numbers.map(|value| Wrap.of(value).w.str())
	out << numbers.map(|value| [Color.red, Color.green][value].str())
	return out.join(' ')
}

// d.v declares `Item.named` too, for the type of this module.
pub fn show_static_methods_of_imported_type() string {
	return Item.named('f') + ' ' + Renamed.named('renamed') + ' ' + Renamed.make().k
}
