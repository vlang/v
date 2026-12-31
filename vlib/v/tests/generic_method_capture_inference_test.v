struct ShowBox {}

fn (b ShowBox) set[T](x T) string {
	return T.name
}

fn pair() (string, string) {
	return 'a', 'b'
}

struct NameBox {}

fn (f NameBox) name[T](x T) string {
	return T.name
}

fn name[T](x T) string {
	return T.name
}

struct Dict {}

fn (d Dict) get_or[T](key string, default T) T {
	return default
}

fn parse(s string, flags ...bool) Dict {
	return Dict{}
}

fn first_url(b ShowBox) string {
	url := 1
	return b.set(url)
}

fn second_url(b ShowBox, url string) string {
	return b.set([url])
}

fn test_generic_method_infers_array_of_parameter_name_not_earlier_local() {
	b := ShowBox{}
	assert first_url(b) == 'int'
	assert second_url(b, 'a') == '[]string'
}

fn test_generic_method_array_of_multi_return_vars() {
	a, b := pair()
	assert name([a, b]) == '[]string'
	assert NameBox{}.name([a, b]) == '[]string'
}

fn test_generic_method_on_variadic_call_result() {
	assert parse('a').get_or('key', 'default') == 'default'
}
