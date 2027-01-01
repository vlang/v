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
