module main

import a as _
import b

fn check_private_c_redeclarations() {
	assert b.take(b.make()) == 1
}
