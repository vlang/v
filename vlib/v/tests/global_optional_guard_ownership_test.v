// vtest vflags: -d ownership -gc none

@[has_globals]
module main

struct Holder {
	value ?string
}

__global holder = Holder{
	value: 'hello'
}

fn read() !string {
	if holder.value == none {
		return error('value is required')
	}
	if value := holder.value {
		return value.trim_space()
	}
	return error('value is required')
}

fn test_global_optional_guard_does_not_consume_the_value() {
	assert read()! == 'hello'
	assert read()! == 'hello'
}

struct ArrayHolder {
mut:
	items ?[]int
}

__global array_holder = ArrayHolder{}

fn read_items() ![]int {
	if items := array_holder.items {
		return items
	}
	return error('missing items')
}

fn test_global_guard_return_has_independent_storage() {
	array_holder.items = [42, 7]
	mut copy := read_items()!
	copy[0] = 0
	assert read_items()! == [42, 7]
}
