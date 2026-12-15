module main

import checks
import srv

fn test_module_selector_wins_over_same_named_enum_member() {
	assert srv.probe() == 256
	assert checks.total() == 49
}
