// https://github.com/vlang/v/issues/37825
// A nested generic call with a plain `int` (literal, cast, or local) must
// use the `int` instance, not the enclosing instance's alias of `int`.
type Id = int

fn kind[T](_ T) string {
	return T.name
}

fn literal_[T](item T) string {
	return kind(item) + ' ' + kind(1)
}

fn cast_[T](item T) string {
	return kind(item) + ' ' + kind(int(1))
}

fn local_[T](item T) string {
	x := 1
	return kind(item) + ' ' + kind(x)
}

fn test_generic_alias_nested_call_keeps_int_instance() {
	assert literal_(Id(7)) == 'Id int'
	assert cast_(Id(7)) == 'Id int'
	assert local_(Id(7)) == 'Id int'
	assert kind(Id(7)) + ' ' + kind(1) == 'Id int'
}
