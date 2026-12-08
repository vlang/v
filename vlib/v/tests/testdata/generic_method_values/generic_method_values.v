module generic_method_values

@[params]
pub struct TextOptions {
pub:
	quote bool
}

// field_text returns the fixture's string field, with quotes when requested.
pub fn field_text[T](value T, options TextOptions) string {
	text := value.s1
	if options.quote {
		return '"${text}"'
	}
	return text
}

// default_value returns the default T for the empty fixture.
pub fn default_value[T](source string) !T {
	if source != '{}' {
		return error('expected an empty fixture')
	}
	return T{}
}
