module main

import demo

fn test_plain_function_in_other_module_sees_static_method_attributes() {
	assert demo.plain_attr_names() == ['inline']
}

fn test_generic_function_in_other_module_sees_static_method_attributes() {
	assert demo.generic_attr_names(1) == ['inline']
}

fn test_plain_function_in_other_module_sees_static_method_params() {
	assert demo.plain_param_names() == ['x']
}

fn plain_receiver_first_params() []string {
	mut names := []string{}
	$for param in demo.ReceiverFirst.at.params {
		names << param.name
	}
	return names
}

fn plain_static_first_params() []string {
	mut names := []string{}
	$for param in demo.StaticFirst.at.params {
		names << param.name
	}
	return names
}

fn generic_receiver_first_params[T](x T) []string {
	_ = x
	mut names := []string{}
	$for param in demo.ReceiverFirst.at.params {
		names << param.name
	}
	return names
}

fn generic_static_first_params[T](x T) []string {
	_ = x
	mut names := []string{}
	$for param in demo.StaticFirst.at.params {
		names << param.name
	}
	return names
}

fn test_params_prefer_receiver_method_over_static_method_in_other_module() {
	assert demo.plain_receiver_first_params() == ['recv_arg']
	assert demo.plain_static_first_params() == ['recv_arg']
	assert demo.generic_receiver_first_params(1) == ['recv_arg']
	assert demo.generic_static_first_params(1) == ['recv_arg']
}

fn test_params_prefer_receiver_method_over_static_method_of_imported_type() {
	assert plain_receiver_first_params() == ['recv_arg']
	assert plain_static_first_params() == ['recv_arg']
	assert generic_receiver_first_params(1) == ['recv_arg']
	assert generic_static_first_params(1) == ['recv_arg']
	assert demo.ReceiverFirst.at('ab', 3) == 5
	assert demo.ReceiverFirst{}.at(4) == 4
	assert demo.StaticFirst.at('ab', 3) == 5
	assert demo.StaticFirst{}.at(4) == 4
}
