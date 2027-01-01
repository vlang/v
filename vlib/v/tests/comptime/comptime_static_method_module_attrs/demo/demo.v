module demo

pub struct Point {
	x int
}

@[inline]
fn Point.at(x int) Point {
	return Point{
		x: x
	}
}

pub fn plain_attr_names() []string {
	mut names := []string{}
	$for attr in Point.at.attributes {
		names << attr.name
	}
	return names
}

pub fn generic_attr_names[T](x T) []string {
	_ = x
	mut names := []string{}
	$for attr in Point.at.attributes {
		names << attr.name
	}
	return names
}

pub fn plain_param_names() []string {
	mut names := []string{}
	$for param in Point.at.params {
		names << param.name
	}
	return names
}
