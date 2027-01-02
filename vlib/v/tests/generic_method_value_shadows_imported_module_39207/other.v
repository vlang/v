module main

import shapes

fn other() int {
	return shapes.sample
}

struct Wrapped[T] {
	value T
}

fn (w Wrapped[T]) names[U](u U) string {
	return 'method ${w.value} ${u}'
}
