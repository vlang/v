module value

pub struct Item {
pub:
	k string = 'imported'
}

// make returns the item of this module, with a text for `k`.
pub fn Item.make() Item {
	return Item{
		k: 'made'
	}
}

// loud returns the text of the item in a different form than the type of `other`.
pub fn (i Item) loud() string {
	return i.k + '!'
}

pub enum Color {
	red
	green
}

pub type Num = string

pub type Either = Item | string

@[params]
pub struct Options {
pub:
	name string = 'imported'
}

pub struct Box[T] {
pub:
	v    T
	name string = 'imported'
}

pub interface Shape {
	side() string
}

@[attribute]
pub struct Skip {}

pub struct Wrap[T] {
pub mut:
	w T
}

pub interface Speaker {
	speak() string
}

// named returns a text that tells the method of this module from that of `other`.
pub fn Item.named(text string) string {
	return 'value ${text}'
}

pub type Renamed = Item

pub fn Wrap.of[T](v T) Wrap[T] {
	return Wrap[T]{
		w: v
	}
}

pub const Item.max = 3
pub const Item.size = 2
pub const Item.first = Item{
	k: 'first'
}
pub const Color.best = Color.green
pub const Wrap.cap = 5
pub const Renamed.limit = 6
