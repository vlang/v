module tallies

// The tests declare an interface `Counter` and a sum type `Mark` in `module main`.
struct Counter {
	start int = 5
	n     int = 6
}

struct Mark {
	text string = 'module mark'
}

// total returns the sum of the fields of a default Counter.
pub fn total() int {
	c := Counter{}
	return c.start + c.n
}

// mark_text returns the text of a default Mark.
pub fn mark_text() string {
	return Mark{}.text
}
