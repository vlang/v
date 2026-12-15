module main

import consumer

fn test_anonymous_return_type_keeps_defining_module() {
	assert consumer.point_x(42) == 42
}

fn test_generic_anonymous_return_types_keep_their_arguments() {
	small, large := consumer.box_values()
	assert small == 7
	assert large == u64(1) << 40
}
