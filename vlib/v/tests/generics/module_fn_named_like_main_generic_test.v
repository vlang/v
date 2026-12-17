import v.tests.testdata.generic_names

type Value = bool | voidptr

// The fixture calls its `create(name string)` by its bare name. That call
// must not ask for this program's `create[string]`.
fn create[T](val T) Value {
	$if T is bool {
		return Value(val)
	} $else {
		$compile_error('create takes a bool')
	}
	return Value(voidptr(0))
}

fn test_module_call_named_like_a_main_generic_does_not_specialize_it() {
	assert generic_names.create_item('test') == 'TEST'
	assert create(true) == Value(true)
}
