module main

import perms

fn test_flag_enum_zero_through_module_prefix() {
	assert perms.Perm.zero().str() == 'Perm{}'
	assert perms.Perm.parse('rw').str() == 'Perm{.read | .write}'
	assert perms.Perm.parse('none').str() == 'Perm{}'
}
