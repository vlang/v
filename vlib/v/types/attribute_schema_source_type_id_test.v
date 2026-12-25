module types

import v.flat

fn test_attribute_schema_collection_trims_source_ids_and_skips_embeds() {
	mut a := flat.FlatAst.new()
	module_id := a.add_val(.module_decl, 'main')
	label := a.add_node(flat.Node{
		kind:  .field_decl
		value: 'label'
		typ:   flat.source_type_id(' \tstring\n')
	})
	count := a.add_node(flat.Node{
		kind:  .field_decl
		value: 'count'
		typ:   flat.source_type_id(' int ')
	})
	embed := a.add_node(flat.Node{ kind: .field_decl, value: 'Embedded' })
	children := a.begin_children()
	for field in [label, count, embed] {
		a.add_child(field)
	}
	schema_id := a.add_node(flat.Node{
		kind:           .struct_decl
		value:          'Route'
		children_start: children
		children_count: 3
	})
	mut tc := TypeChecker.new(&a)
	tc.top_level_idx = [int(module_id), int(schema_id)]
	tc.declaration_attributes[int(schema_id)] = ['attribute']
	tc.collect_attribute_schemas()
	schemas := tc.attribute_schemas['Route'] or { panic('missing Route schema') }
	assert schemas.len == 1
	assert schemas[0].module == 'main'
	assert schemas[0].fields.len == 2
	assert schemas[0].fields[0].name == 'label'
	assert schemas[0].fields[0].type_id == flat.source_type_string
	assert schemas[0].fields[1].name == 'count'
	assert schemas[0].fields[1].type_id == flat.source_type_int
	assert tc.attribute_field_kind(schemas[0].fields[0].type_id) == .string_
	assert tc.attribute_field_kind(schemas[0].fields[1].type_id) == .integer
}

fn test_attribute_schema_field_ids_keep_alias_and_wrapper_classification() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Count'), flat.source_type_int)
	tc.enum_names[flat.source_type_id('Method')] = true
	assert tc.attribute_field_kind(flat.source_type_id('Count')) == .integer
	assert tc.attribute_field_kind(flat.source_type_bool) == .boolean
	assert tc.attribute_field_kind(flat.source_type_id('Method')) == .enum_
	assert tc.attribute_field_kind(flat.source_type_id('[]int')) == .array_
	for spelling in ['?int', '&int', 'map[string]int'] {
		assert tc.attribute_field_kind(flat.source_type_id(spelling)) == .unsupported
	}
}

fn test_attribute_array_token_boundaries() {
	assert attribute_array_parts("c'abc'") == ["c'abc'"]
	assert attribute_array_parts('1 2\n3, - /* sign */ 4') == ['1', '2', '3', '-4']
	assert attribute_array_parts('.none .read .write') == ['.none', '.read', '.write']
	assert attribute_array_parts('1 -2; 3') == ['1', '-2', '3']
	assert attribute_array_parts("'a'\n'b'") == ["'a'", "'b'"]
	assert attribute_array_parts("'a' 'b'") == ["'a' 'b'"]
	assert attribute_array_parts('1 - 2') == ['1 - 2']
	assert attribute_array_parts('\n  1\n    - 2\n') == ['1\n    - 2']
	assert attribute_array_parts('\n  1\n  - 2\n') == ['1', '-2']
	assert attribute_array_parts('\n  1\n    -2\n') == ['1', '-2']
	assert attribute_array_parts('-\n  1\n - 2') == ['-1\n - 2']
	assert attribute_array_parts('-\n  1\n- 2') == ['-1', '-2']
}

fn test_attribute_array_integer_bounds() {
	signed := IntegerTypeRange{
		bits: 128
	}
	unsigned := IntegerTypeRange{
		bits:        128
		is_unsigned: true
	}
	assert !attribute_integer_outside_range('9223372036854775808', signed)
	assert !attribute_integer_outside_range('-170141183460469231731687303715884105728', signed)
	assert attribute_integer_outside_range('170141183460469231731687303715884105728', signed)
	assert !attribute_integer_outside_range('0x10000000000000000', unsigned)
	assert attribute_integer_outside_range('0x100000000000000000000000000000000', unsigned)
	assert attribute_integer_outside_range('-1', unsigned)
	assert !attribute_integer_outside_range('-18446744073709551616', IntegerTypeRange{ bits: 65 })
	assert attribute_integer_outside_range('18446744073709551616', IntegerTypeRange{ bits: 65 })
	assert !attribute_integer_outside_range('0x1' + '0'.repeat(64), IntegerTypeRange{ bits: 257, is_unsigned: true })
}

fn test_attribute_schema_enum_id_keeps_written_module_and_short_lookup_order() {
	mut a := flat.FlatAst.new()
	written := a.add_val(.enum_decl, 'declared.Method')
	local := a.add_val(.enum_decl, 'current.Method')
	short := a.add_val(.enum_decl, 'Method')
	mut tc := TypeChecker.new(&a)
	tc.first_type_declaration_ids[flat.source_type_id('declared.Method')] = int(written)
	tc.first_type_declaration_ids[flat.source_type_id('current.Method')] = int(local)
	tc.first_type_declaration_ids[flat.source_type_id('Method')] = int(short)
	id := flat.source_type_id('declared.Method')
	assert tc.attribute_enum_decl(id, 'current')? == written
	tc.first_type_declaration_ids.delete(flat.source_type_id('declared.Method'))
	assert tc.attribute_enum_decl(id, 'current')? == local
	tc.first_type_declaration_ids.delete(flat.source_type_id('current.Method'))
	assert tc.attribute_enum_decl(id, 'current')? == short
	tc.first_type_declaration_ids.delete(flat.source_type_id('Method'))
	assert tc.attribute_enum_decl(id, 'current') == none
}
