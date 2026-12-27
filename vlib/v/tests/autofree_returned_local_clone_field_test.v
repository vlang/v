struct Ref {
	n int
}

const one = Ref{1}

struct Name {
	text string
}

fn (n Name) clone() Name { return Name{n.text.clone()} }

struct Item {
	id   string
	ref  &Ref
	name Name
}

fn list(i Item) []Item {
	mut l := []Item{}
	l << i
	return l
}

fn test_returned_local_clone_field() {
	i := Item{ id: 'a'.repeat(3), ref: &one }
	assert list(i).len == 1
}
