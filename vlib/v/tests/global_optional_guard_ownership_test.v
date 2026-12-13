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
