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

// ReceiverFirst and StaticFirst have a receiver and a static method of the same name. `.params`
// reflects the receiver method in both declaration orders.
pub struct ReceiverFirst {}

pub fn (r ReceiverFirst) at(recv_arg int) int {
	return recv_arg
}

pub fn ReceiverFirst.at(static_a string, static_b int) int {
	return static_a.len + static_b
}

pub struct StaticFirst {}

pub fn StaticFirst.at(static_a string, static_b int) int {
	return static_a.len + static_b
}

pub fn (s StaticFirst) at(recv_arg int) int {
	return recv_arg
}

pub fn plain_receiver_first_params() []string {
	mut names := []string{}
	$for param in ReceiverFirst.at.params {
		names << param.name
	}
	return names
}

pub fn plain_static_first_params() []string {
	mut names := []string{}
	$for param in StaticFirst.at.params {
		names << param.name
	}
	return names
}

pub fn generic_receiver_first_params[T](x T) []string {
	_ = x
	mut names := []string{}
	$for param in ReceiverFirst.at.params {
		names << param.name
	}
	return names
}

pub fn generic_static_first_params[T](x T) []string {
	_ = x
	mut names := []string{}
	$for param in StaticFirst.at.params {
		names << param.name
	}
	return names
}
