module main

import consumer

fn test_anonymous_return_type_keeps_defining_module() {
	assert consumer.point_x(42) == 42
}
