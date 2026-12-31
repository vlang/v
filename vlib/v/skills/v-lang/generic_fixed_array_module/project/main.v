module main

import box

struct Loop {
	id   string
	text string
}

fn pair() [2]Loop {
	return [Loop{'a', 'one'}, Loop{'b', 'two'}]!
}

fn main() {
	println(box.bound(pair).get()[0].text)
}
