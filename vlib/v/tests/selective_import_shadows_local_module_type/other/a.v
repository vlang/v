module other

struct Item {
	k int = 9
}

fn Item.make() Item {
	return Item{
		k: 10
	}
}

fn (i Item) loud() int {
	return i.k * 2
}

enum Color {
	blue
	yellow
}

type Num = int

type Either = Item | int

type ItemFn = fn (Item) Item

@[params]
struct Options {
	name int = 9
}

struct Box[T] {
	v    T
	name int = 9
}

interface Shape {
	side() int
}

struct Skip {}

struct URL {
	k int
}

struct Wrap[T] {
	local T
}

interface Speaker {
	speak() int
}

struct Holder {
	Item
	opt   ?Item
	list  []Item
	named map[string]Item
	tuple fn () (Item, int) = make_pair
}

const local_item = Item{
	k: 12
}

const local_items = [Item{
	k: 13
}]

pub fn f() int {
	return Item{}.k
}

fn make_pair() (Item, int) {
	return Item{}, 1
}

fn make_color() (Color, int) {
	return Color.yellow, 1
}

fn make_result(ok bool) !(Item, int) {
	if !ok {
		return error('no pair')
	}
	return Item{}, 1
}

fn make_option(ok bool) ?(Item, int) {
	if !ok {
		return none
	}
	return Item{}, 1
}

fn make_references() (&Item, []Item) {
	return &Item{}, [Item{}]
}

fn make_alias() (Num, int) {
	return Num(3), 1
}

fn make_nested() (?Item, map[string][]Item, [2]Item) {
	return Item{}, {
		'a': [Item{}]
	}, [2]Item{}
}

fn make_channel() (chan Item, int) {
	ch := chan Item{cap: 1}
	ch <- Item{}
	return ch, 1
}

fn make_callback() (ItemFn, int) {
	return fn (i Item) Item {
		return Item{
			k: i.k + 1
		}
	}, 1
}

fn make_plain_callback() fn (Item) (Item, int) {
	return fn (i Item) (Item, int) {
		return i, 5
	}
}

fn make_box() (Box[Item], int) {
	return Box[Item]{}, 1
}

fn make_either() (Either, int) {
	return Either(Item{}), 1
}

fn sum_items(items ...Item) int {
	mut total := 0
	for item in items {
		total += item.k
	}
	return total
}

fn many_items() []Item {
	return [Item{}, Item{
		k: 1
	}]
}

fn pair_of[T](v T) (T, Item) {
	return v, Item{}
}

pub fn local_uses() string {
	mut out := []string{}
	out << Item{}.k.str()
	out << Item.make().k.str()
	out << Item{}.loud().str()
	out << Color.blue.str()
	out << (Num(2) + 1).str()
	out << [2]Item{}[1].k.str()
	out << []Item{len: 2}[1].k.str()
	out << Box[int]{}.name.str()
	a, b := make_pair()
	out << (a.k + b).str()
	c, d := make_imported_pair()
	out << c.k + d.str()
	e, g := make_imported_color()
	out << e.str() + g.str()
	out << Holder{}.k.str()
	h, i := make_renamed()
	out << h.k + i.str()
	url, _ := make_url() or { panic(err) }
	out << url.host + URL{}.k.str()
	return out.join(' ')
}

type Renamed = int

// Constants of the types of this module, two of which the types of `value` have too.
const Item.max = 'own'
const Item.size = 4
const Item.only = 11
const Color.best = Color.yellow
const Wrap.cap = 50

pub fn local_type_constants() string {
	sized := [Item.size]int{}
	lengths, item, color := make_sized()
	return '${Item.max} ${sized.len} ${Item.only} ${Color.best} ${Wrap.cap} ${lengths.len} ${item.k} ${color}'
}

type OfInstance = string
type OfSelected = string
type OfQualified = string
type OfAlias = string
