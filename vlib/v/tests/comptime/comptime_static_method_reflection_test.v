struct Point {
	x int
}

@[inline]
fn Point.at(x int) Point {
	return Point{
		x: x
	}
}

fn plain_attrs() []string {
	mut names := []string{}
	$for attr in Point.at.attributes {
		names << attr.name
	}
	return names
}

fn generic_attrs[T](x T) []string {
	_ = x
	mut names := []string{}
	$for attr in Point.at.attributes {
		names << attr.name
	}
	return names
}

fn plain_params() []string {
	mut names := []string{}
	$for param in Point.at.params {
		names << param.name
	}
	return names
}

fn generic_params[T](x T) []string {
	_ = x
	mut names := []string{}
	$for param in Point.at.params {
		names << param.name
	}
	return names
}

fn test_plain_function_sees_static_method_attributes() {
	assert plain_attrs() == ['inline']
}

fn test_generic_function_sees_static_method_attributes() {
	assert generic_attrs(1) == ['inline']
}

fn test_plain_function_sees_static_method_params() {
	assert plain_params() == ['x']
}

fn test_generic_function_sees_static_method_params() {
	assert generic_params(1) == ['x']
}
