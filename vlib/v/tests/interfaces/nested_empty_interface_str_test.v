interface Value {}

interface Other {}

struct Point {
	x int
	y int
}

struct Holder {
	v     Value
	other Other
}

fn make(v Value) Holder {
	return Holder{
		v:     v
		other: Other('s')
	}
}

// An interface field is printed with the value boxed in it. The printer of a nested
// interface lists only the types boxed in that interface, which must cover them.
fn test_interface_fields_print_the_values_boxed_in_them() {
	assert '${make(Value(5))}' == "Holder{\n    v: Value(5)\n    other: Other('s')\n}"
	vals := [Value(Point{3, 4}), Value('str')]
	h := Holder{
		v:     vals[0]
		other: Other(Point{5, 6})
	}
	assert '${h}'.contains('v: Value(Point{')
	assert '${h}'.contains('other: Other(Point{')
	assert '${h}'.contains('x: 5')
}

// The message of a failed `assert` prints an empty interface, which covers every
// type that it can hold, `?Named` among them. That case must read the value as a
// `?Named`, not as the placeholder option type.
interface HeldValue {}

interface Named {
	name() string
}

struct Record {
	label string
}

fn (r &Record) name() string {
	return r.label
}

type MaybeNamed = ?Named

fn optional_alias_name(item MaybeNamed) string {
	value := item or { return 'none' }
	return value.name()
}

fn test_empty_interface_str_compiles_next_to_an_optional_interface() {
	held := HeldValue(1)
	arr := [&held, &held]
	assert arr[0] == arr[1]
	record := &Record{
		label: 'record'
	}
	assert optional_alias_name(record) == 'record'
	wrapped := ?Named(none)
	assert optional_alias_name(wrapped) == 'none'
}

struct EmptyErrorHolder {
	err IError
}

struct EmptyErrorEnvelope {
	holder EmptyErrorHolder
}

struct EmptyErrorSource {
mut:
	calls int
}

fn (mut source EmptyErrorSource) error() IError {
	source.calls++
	return EmptyErrorHolder{}.err
}

fn test_empty_error_stringification() {
	holder := EmptyErrorHolder{}
	assert holder.err.str() == 'nil'
	assert '${holder.err}' == 'nil'
	assert '${holder}'.contains('err: nil')
	envelope := EmptyErrorEnvelope{}
	assert '${envelope}'.contains('err: nil')
	errors := [holder.err, error('present')]
	assert '${errors}'.contains('nil')
}

fn test_error_stringification_distinguishes_empty_none_and_concrete() {
	empty := EmptyErrorHolder{}
	none_error := EmptyErrorHolder{ err: none }
	errors := [
		empty.err,
		none_error.err,
		IError(Error{}),
		error(''),
		error_sentinel,
		error_with_code('detail', 37),
	]
	expected := ['nil', 'none', '', '', 'error', 'detail; code: 37']
	for i, err in errors {
		assert err.str() == expected[i]
		assert '${err}' == expected[i]
	}
}

fn test_empty_error_stringification_evaluates_source_once() {
	mut source := EmptyErrorSource{}
	assert '${source.error()}' == 'nil'
	assert source.calls == 1
}
