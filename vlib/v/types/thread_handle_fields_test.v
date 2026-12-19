module types

import v.flat

// A `thread T` handle is not T: looking it up by its unqualified name must not
// return T's fields, or autofree frees them through the handle.
fn test_thread_handle_of_module_struct_has_no_fields() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'tools.v'
	tc.cur_module = 'tools'
	fields := [StructField{
		name: 'text'
		typ:  Type(string_)
	}]
	tc.structs[flat.source_type_id('tools.Run')] = fields
	tc.structs[flat.source_type_id('Run')] = fields

	assert tc.struct_fields_for_type(flat.source_type_id('tools.Run')).len == 1
	assert tc.struct_fields_for_type(flat.source_type_id('thread tools.Run')).len == 0
	assert tc.struct_fields_for_type(flat.source_type_id('thread Run')).len == 0
}
