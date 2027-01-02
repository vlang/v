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
