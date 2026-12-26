import perms { Access, Perm }

type AccessAlias = Access

const no_access = Access.zero()

fn empty_perm() Perm {
	return Perm.zero()
}

fn test_flag_enum_zero_through_a_selective_import() {
	a := Access.zero()
	assert a.is_empty()
	assert '${a}' == 'Access{}'
	assert no_access.is_empty()
	assert empty_perm().str() == 'Perm{}'
	mut b := Access.zero()
	b.set(.write)
	assert b == Access.write
}

fn test_flag_enum_zero_through_an_alias() {
	assert AccessAlias.zero().is_empty()
}

fn test_a_static_zero_of_the_module_is_still_called() {
	assert Perm.parse('rw') == Perm.read | Perm.write
}
