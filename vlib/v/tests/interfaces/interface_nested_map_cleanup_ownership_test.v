// vtest vflags: -d ownership -gc none

interface Animal {
	breed string
}

struct Dog {
	breed string
}

struct Holder {
	x Animal
}

struct Holder2 {
	x     map[string]Holder
	breed string
}

fn test_interface_nested_map_cleanup() {
	a := Animal(Dog{'hi'})
	h := Holder{a}
	h2 := Holder2{map[string]Holder{
		'key': h
	}, 'N/A'}
	a2 := Animal(h2)
	assert '${a2}'.len > 0
}
