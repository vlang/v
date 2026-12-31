// The only generic calls and the only `$for` of this file are in default field values, or in the
// methods that such a loop reaches. A generic call anywhere else would have the compiler
// specialize generics anyway, so keep other tests out of this file.
fn shown[T](value T) string {
	return 'shown ${value}'
}

struct Command {}

fn (c Command) run() string {
	return shown(1)
}

struct Holder {
	callback fn () string = fn () string {
		mut result := ''
		$for method in Command.methods {
			result += Command{}.$method()
		}
		return result
	}
}

struct Outer {
	Holder
}

@[params]
struct Options {
	text string = fn () string {
		mut result := ''
		$for method in Command.methods {
			result += '${method.name}: ' + Command{}.$method()
		}
		return result
	}()
}

fn text_of(options Options) string {
	return options.text
}

fn test_default_field_values_with_a_comptime_loop() {
	assert Holder{}.callback() == 'shown 1'
	assert Outer{}.callback() == 'shown 1'
	assert text_of() == 'run: shown 1'
}
