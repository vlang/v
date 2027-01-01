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

// ReceiverFirst and StaticFirst have a receiver and a static method of the same name. `.params`
// reflects the receiver method in both declaration orders.
struct ReceiverFirst {}

fn (r ReceiverFirst) at(recv_arg int) int {
	return recv_arg
}

fn ReceiverFirst.at(static_a string, static_b int) int {
	return static_a.len + static_b
}

struct StaticFirst {}

fn StaticFirst.at(static_a string, static_b int) int {
	return static_a.len + static_b
}

fn (s StaticFirst) at(recv_arg int) int {
	return recv_arg
}

fn plain_receiver_first_params() []string {
	mut names := []string{}
	$for param in ReceiverFirst.at.params {
		names << param.name
	}
	return names
}

fn plain_static_first_params() []string {
	mut names := []string{}
	$for param in StaticFirst.at.params {
		names << param.name
	}
	return names
}

fn generic_receiver_first_params[T](x T) []string {
	_ = x
	mut names := []string{}
	$for param in ReceiverFirst.at.params {
		names << param.name
	}
	return names
}

fn generic_static_first_params[T](x T) []string {
	_ = x
	mut names := []string{}
	$for param in StaticFirst.at.params {
		names << param.name
	}
	return names
}

fn test_params_prefer_receiver_method_over_static_method_of_the_same_name() {
	assert plain_receiver_first_params() == ['recv_arg']
	assert plain_static_first_params() == ['recv_arg']
	assert generic_receiver_first_params(1) == ['recv_arg']
	assert generic_static_first_params(1) == ['recv_arg']
	assert ReceiverFirst.at('ab', 3) == 5
	assert ReceiverFirst{}.at(4) == 4
	assert StaticFirst.at('ab', 3) == 5
	assert StaticFirst{}.at(4) == 4
}
