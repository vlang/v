module main

import a.other
import a.server

fn test_imported_module_wins_over_const_with_method() {
	other.run()!
	n := server.start()!
	assert n == 3
}
