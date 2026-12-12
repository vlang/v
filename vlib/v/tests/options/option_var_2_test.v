struct Foo {
	name ?string
}

fn test_option_var() {
	foo := Foo{}
	other := foo.name

	println(typeof(other).name)
	if name := other {
		println('with name: ${name}')
		assert false
	} else {
		println('without name')
		assert true
	}

	mut counter := 0
	val := other or {
		counter++
		'default'
	}

	assert val == 'default'
	assert counter == 1
}

const var = get_var()

fn get_var() ?string {
	return none
}

fn test_optional_constant_fallback() {
	a := var or { 'default' }
	assert dump(a) == 'default'
}

struct Struct {
	error ?string
}

fn result_function() !Struct {
	return error('This is an error')
}

fn test_optional_field_from_error_message() {
	some_struct := result_function() or {
		Struct{
			error: err.msg()
		}
	}
	// some_struct.error?
	assert some_struct.error or { 'missing' } == 'This is an error'
}
