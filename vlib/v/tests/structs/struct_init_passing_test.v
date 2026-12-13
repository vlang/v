// vtest vflags: -w

module main

import v.tests.testdata.generic_method_values

struct Definition {
	s1 string = 'fixture'
}

struct Logic {
	run fn () string @[required]
}

fn test_main() {
	logic := Logic{
		run: fn () string {
			return generic_method_values.field_text(Definition{}, quote: true)
		}
	}
	assert logic.run() == '"fixture"'
}
