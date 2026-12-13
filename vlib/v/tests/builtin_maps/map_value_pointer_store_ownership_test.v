// vtest vflags: -d ownership -gc none

struct Item {
mut:
	value int
}

fn test_storing_a_pointer_into_a_value_map_keeps_no_borrow() {
	mut values := map[string]Item{}
	mut source := Item{
		value: 2
	}
	values['key'] = &source
	source.value = 3
	assert values['key'].value == 2
}
