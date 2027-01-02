module main

import colors { Color, Shade }

type Choice = Shade | int

fn main() {
	color := Color.blue
	println(color)
	println(local_color())
	println(Holder{})
	match local_color() {
		.blue {}
	}
	other := Color.green
	match other {
		Color.red {}
		Color.red {}
		else {}
	}
	choice := Choice(1)
	match choice {
		Shade {}
		Shade {}
		int {}
	}
	mut numbers := [2, 1]
	numbers.sort(a < int(Color.green))
}
