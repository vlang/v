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

// https://github.com/vlang/v/issues/35174
// The interpolation of an imported flag enum's zero() must keep the enum type
// instead of printing a plain int.
fn test_flag_enum_zero_interpolation_through_module_prefix() {
	assert '${perms.Perm.zero()}' == 'Perm{}'
	stored := '${perms.Perm.zero()}'
	assert stored == 'Perm{}'
	assert ['${perms.Perm.zero()}'] == ['Perm{}']
}

fn test_flag_enum_zero_with_local_same_named_enum() {
	assert perms.Perm.zero().str() == 'Perm{}'
	assert (perms.Perm.zero() | perms.Perm.read).str() == 'Perm{.read}'
	assert Perm.other.str() == 'other'
}

enum Access {
	other
}

fn Access.zero() int {
	return 47
}

fn test_module_zero_with_local_static_method() {
	assert Access.zero() == 47
	assert perms.Access.zero().str() == 'Access{}'
	assert (perms.Access.zero() | perms.Access.write).str() == 'Access{.write}'
}
