struct ParenGenericHolder[T] {
	value T
}

fn (h ParenGenericHolder[T]) names[U](_ U) string {
	return '${T.name},${U.name}'
}

fn (h ParenGenericHolder[T]) echo[U](u U) U {
	return u
}

fn paren_generic_kind[T]() string {
	return T.name
}

fn paren_generic_id[T](value T) T {
	return value
}

struct ParenGenericPlain {
	value int
}

fn (p ParenGenericPlain) echo(u int) int {
	return u
}

fn paren_generic_plain_add(a int, b int) int {
	return a + b
}

fn test_parenthesized_generic_method_call() {
	h := ParenGenericHolder[bool]{true}
	assert (h.names[int])(1) == 'bool,int'
	assert (h.echo[string])('x') == 'x'
	bound := h.names[int]
	assert bound(2) == 'bool,int'
}

fn test_parenthesized_generic_function_call() {
	assert (paren_generic_kind[int])() == 'int'
	assert (paren_generic_kind[string])() == 'string'
	assert (paren_generic_id[int])(3) == 3
}

fn test_parenthesized_non_generic_calls_still_work() {
	p := ParenGenericPlain{1}
	assert (p.echo)(4) == 4
	assert paren_generic_plain_add(2, 3) == 5
}
