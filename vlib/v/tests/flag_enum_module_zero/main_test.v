module main

import perms

// Same short name as the imported flag enum, but not a flag enum itself.
// `perms.Perm.zero()` must still resolve through the module prefix instead of
// matching this local enum.
enum Perm {
	other
}

fn test_flag_enum_zero_through_module_prefix() {
	assert perms.Perm.zero().str() == 'Perm{}'
	assert perms.Perm.parse('rw').str() == 'Perm{.read | .write}'
	assert perms.Perm.parse('none').str() == 'Perm{}'
}

fn test_flag_enum_zero_with_local_same_named_enum() {
	assert perms.Perm.zero().str() == 'Perm{}'
	assert (perms.Perm.zero() | perms.Perm.read).str() == 'Perm{.read}'
	assert Perm.other.str() == 'other'
}
