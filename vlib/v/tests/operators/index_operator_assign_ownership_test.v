// vtest vflags: -d ownership -gc none

struct Box {
mut:
	values []string
}

fn (box Box) [] (index int) string {
	return box.values[index]
}

fn (mut box Box) []= (index int, value string) {
	box.values[index] = value
}

fn test_index_operator_assignment_drops_through_the_setter() {
	mut box := Box{
		values: ['a']
	}
	box[0] = 'b'
	assert box.values[0] == 'b'
}
