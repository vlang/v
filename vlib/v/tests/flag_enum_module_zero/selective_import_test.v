import perms { Access, Level, Perm }

type AccessAlias = Access

fn (a AccessAlias) describe() string {
	return 'alias ${a.is_empty()}'
}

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
	z := AccessAlias.zero()
	assert z.is_empty()
	assert typeof(z).name == 'AccessAlias'
	assert z.describe() == 'alias true'
	assert AccessAlias.zero().describe() == 'alias true'
}

fn test_a_static_zero_of_the_module_is_still_called() {
	assert Level.zero() == Level.high
	assert Perm.parse('rw') == Perm.read | Perm.write
}
