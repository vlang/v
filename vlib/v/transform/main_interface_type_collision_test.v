module transform

import v.flat
import v.types

fn test_generic_main_type_is_locked_against_an_imported_interface() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.interface_names[flat.source_type_id('orm.Connection')] = true
	tc.interface_names[flat.source_type_id('main.Local')] = true
	tc.interface_names[flat.source_type_id('builtin.Copy')] = true
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	connection := flat.source_type_id('Connection')
	main_connection := flat.source_type_id('main.Connection')
	t.structs[connection] = StructInfo{
		name:   connection
		module: 'main'
	}
	for indexed in [false, true] {
		if indexed {
			t.rebuild_non_main_type_short_names()
		}
		assert t.type_short_name_has_non_main_owner(connection)
		assert !t.type_short_name_has_non_main_owner(flat.source_type_id('Local'))
		assert !t.type_short_name_has_non_main_owner(flat.source_type_id('Copy'))
		assert t.lock_colliding_main_generic_type_text(connection, 'orm') == main_connection
		assert t.generic_arg_for_call_and_decl_module(connection, 'main', 'orm') == main_connection
		assert t.lock_colliding_main_generic_type_text(flat.source_type_id('[]Connection'), 'orm') ==
			flat.source_type_id('[]main.Connection')
		assert t.lock_colliding_main_generic_type_text(flat.source_type_id('orm.Connection'), 'orm') ==
			flat.source_type_id('orm.Connection')
	}
}
