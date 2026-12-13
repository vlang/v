// fixes https://github.com/vlang/v/issues/11564, test is copied from the code by https://github.com/ken0x0a and formatted
import v.tests.testdata.option_inputs

struct SA {}

struct SB {}

struct SC {}

type Sum = SA | SB | SC

struct App {
	s map[string]Sum
	t bool
}

fn init_app(input map[string]option_inputs.Value) ?App {
	app := App{
		t: (input['t'] or { option_inputs.Value(false) }) as bool
		s: if value := input['a'] {
			// Keep option propagation inside the field initializer.
			entries := return_option(value)?
			entries
		} else {
			map[string]Sum{}
		}
	}
	return app
}

fn return_option(input option_inputs.Value) ?map[string]Sum {
	if input is string {
		return {
			'a': Sum(SA{})
		}
	}
	return none
}

fn test_init_multiple_branches() {
	empty := init_app(map[string]option_inputs.Value{}) or { panic('expected an empty app') }
	assert !empty.t
	assert empty.s.len == 0

	app := init_app({
		't': option_inputs.Value(true)
		'a': option_inputs.Value('present')
	}) or { panic('expected a populated app') }
	assert app.t
	assert app.s == {
		'a': Sum(SA{})
	}

	assert init_app({
		'a': option_inputs.Value(1)
	}) == none
}
