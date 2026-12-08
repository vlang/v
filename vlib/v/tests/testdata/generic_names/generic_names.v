module generic_names

@[params]
pub struct DecodeOptions {
pub:
	second int = 2
}

// decode specializes the fixture for its array input with default options.
pub fn decode[T](source string, options DecodeOptions) !T {
	$if T is []int {
		if source == '[1, 2]' {
			return [1, options.second]
		}
	}
	return error('unexpected fixture input')
}

fn create(name string) string {
	return name.to_upper()
}

// create_item calls the module's own create function.
pub fn create_item(name string) string {
	return create(name)
}
