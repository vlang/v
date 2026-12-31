module orm

import time

enum MetaStatus {
	first
	second
}

struct MetaEmbedded {
	enabled bool
	ratio   ?f64
}

type MetaInt = int

struct MetaModel {
	MetaEmbedded
	id              int @[primary]
	alias           MetaInt
	optional        ?int
	created         time.Time
	deleted         ?time.Time
	status          MetaStatus
	text            ?string
	renamed         string @[sql: 'custom_name']
	skipped         string @[skip]
	skipped_sql     string @[sql: '-']
	values          []string
	optional_values ?[]string
}

struct MetaRelation {
	id int
}

struct MetaPrimaryModel {
	id       int @[primary]
	uid      int @[sql: 'user_id']
	name     string
	optional ?int = 5
	relation MetaRelation
}

fn test_struct_meta_collects_fields_and_types() {
	meta := struct_meta[MetaModel]()
	assert meta.map(it.name) == ['MetaEmbedded.enabled', 'MetaEmbedded.ratio', 'id', 'alias', 'optional',
		'created', 'deleted', 'status', 'text', 'renamed', 'values', 'optional_values']
	assert meta.filter(it.name == 'MetaEmbedded.enabled')[0].typ == type_idx['bool']
	assert meta.filter(it.name == 'MetaEmbedded.ratio')[0].typ == type_idx['f64']
	assert meta.filter(it.name == 'id')[0].typ == type_idx['int']
	assert meta.filter(it.name == 'alias')[0].typ == type_idx['int']
	assert meta.filter(it.name == 'optional')[0].typ == type_idx['int']
	assert meta.filter(it.name == 'created')[0].typ == time_
	assert meta.filter(it.name == 'deleted')[0].typ == time_
	assert meta.filter(it.name == 'status')[0].typ == enum_
	assert meta.filter(it.name == 'text')[0].typ == type_string
	embedded_ratio := meta.filter(it.name == 'MetaEmbedded.ratio')[0]
	assert embedded_ratio.nullable
	values := meta.filter(it.name == 'values')[0]
	assert values.is_arr
	assert !values.nullable
	optional_values := meta.filter(it.name == 'optional_values')[0]
	assert optional_values.is_arr
	assert optional_values.nullable
	primary := meta.filter(it.name == 'id')[0]
	assert primary.attrs.any(it.name == 'primary')
	renamed := meta.filter(it.name == 'renamed')[0]
	assert renamed.attrs.any(it.name == 'sql' && it.arg == 'custom_name')
}

fn test_table_from_struct_meta_names_and_columns() {
	meta := struct_meta[MetaModel]()
	table := table_from_struct_meta('orm.MetaModel[int]', meta, [])
	assert table.name == 'metamodel'
	assert table.fields == meta.map(it.name)
	assert table.columns == meta.map(sql_field_name(it))
	assert 'custom_name' in table.columns

	custom := table_from_struct_meta('models.User', meta, [
		VAttribute{
			name:    'table'
			has_arg: true
			arg:     "'custom_users'"
			kind:    .string
		},
	])
	assert custom.name == 'custom_users'

	qualified := table_from_struct_meta('models.User', meta, [
		VAttribute{
			name:    'orm.table'
			has_arg: true
			arg:     'qualified_users'
			kind:    .string
		},
	])
	assert qualified.name == 'qualified_users'
}

fn test_meta_sql_field_name_lookup() {
	meta := struct_meta[MetaModel]()
	assert meta_sql_field_name(meta, 'id') == 'id'
	assert meta_sql_field_name(meta, 'renamed') == 'custom_name'
	assert meta_sql_field_name(meta, 'custom_name') == 'custom_name'
	assert meta_sql_field_name(meta, 'enabled') == 'MetaEmbedded.enabled'
	assert meta_sql_field_name(meta, 'unknown') == 'unknown'
}

fn test_orm_table_sql_field_name_lookup() {
	table := Table{
		fields:  ['id', 'renamed']
		columns: ['id', 'custom_name']
	}
	assert orm_table_sql_field_name(table, 'renamed') == 'custom_name'
	assert orm_table_sql_field_name(table, 'custom_name') == 'custom_name'
	assert orm_table_sql_field_name(table, 'id') == 'id'
	assert orm_table_sql_field_name(table, 'other') == 'other'
	empty_column := Table{
		fields:  ['x']
		columns: ['']
	}
	assert orm_table_sql_field_name(empty_column, 'x') == 'x'
}

fn test_orm_field_attrs_from_strings_parses_kinds() {
	attrs, skip := orm_field_attrs_from_strings(['primary', 'skip'])
	assert skip
	assert attrs.len == 2
	assert attrs[0].name == 'primary'
	assert !attrs[0].has_arg
	assert attrs[1].name == 'skip'

	sql_skip, sql_skip_flag := orm_field_attrs_from_strings(['sql: -'])
	assert sql_skip_flag
	assert sql_skip[0].arg == '-'

	cases := ['flag: true', 'cond: if debug', "single: 'quoted'", 'double: "quoted"', 'size: 50',
		'sql: serial', 'sql: int', 'sql: custom_col', "table: 'users'"]
	expected_kinds := [AttributeKind.bool, AttributeKind.comptime_define, AttributeKind.string,
		AttributeKind.string, AttributeKind.number, AttributeKind.plain, AttributeKind.plain,
		AttributeKind.string, AttributeKind.string]
	for i, raw in cases {
		parsed, _ := orm_field_attrs_from_strings([raw])
		assert parsed[0].kind == expected_kinds[i], raw
	}
	single, _ := orm_field_attrs_from_strings(["single: 'quoted'"])
	assert single[0].arg == 'quoted'
	double, _ := orm_field_attrs_from_strings(['double: "quoted"'])
	assert double[0].arg == 'quoted'
	table_attr, _ := orm_field_attrs_from_strings(["table: 'users'"])
	assert table_attr[0].arg == 'users'
	empty, _ := orm_field_attrs_from_strings(['x:'])
	assert empty[0].has_arg
	assert empty[0].arg == ''
}

fn test_orm_attr_name_arg() {
	name, arg, has_arg := orm_attr_name_arg('sql: custom ')
	assert name == 'sql'
	assert arg == 'custom'
	assert has_arg
	plain_name, plain_arg, plain_has_arg := orm_attr_name_arg(' primary ')
	assert plain_name == 'primary'
	assert plain_arg == ''
	assert !plain_has_arg
}

fn test_orm_metadata_field_type_classification() {
	assert orm_metadata_field_type(type_idx['int'], '?int', '?int', false, false) == type_idx['int']
	assert orm_metadata_field_type(0, 'time.Time', 'time.Time', false, false) == time_
	assert orm_metadata_field_type(0, 'other', '?time.Time', false, false) == time_
	assert orm_metadata_field_type(0, 'MetaStatus', 'MetaStatus', false, true) == enum_
	assert orm_metadata_field_type(0, 'MetaEmbedded', 'MetaEmbedded', true, false) == type_idx['int']
	assert orm_metadata_field_type(77, 'unknown', 'unknown', false, false) == 77
}

fn test_sql_field_type_and_name() {
	assert sql_field_type(TableField{
		typ:   type_idx['int']
		attrs: [VAttribute{ name: 'serial' }]
	}) == serial
	assert sql_field_type(TableField{
		typ:   type_idx['int']
		attrs: [
			VAttribute{
				name:    'sql'
				has_arg: true
				arg:     'serial'
				kind:    .plain
			},
		]
	}) == serial
	assert sql_field_type(TableField{
		typ:   type_string
		attrs: [
			VAttribute{
				name:    'sql'
				has_arg: true
				arg:     'int'
				kind:    .plain
			},
		]
	}) == type_idx['int']
	assert sql_field_type(TableField{ typ: type_string }) == type_string
	// A string sql attribute is a column name, not a type.
	assert sql_field_type(TableField{
		typ:   type_string
		attrs: [
			VAttribute{
				name:    'sql'
				has_arg: true
				arg:     'int'
				kind:    .string
			},
		]
	}) == type_string

	assert sql_field_name(TableField{
		name:  'x'
		attrs: [
			VAttribute{
				name:    'sql'
				has_arg: true
				arg:     "'y'"
				kind:    .string
			},
		]
	}) == 'y'
	assert sql_field_name(TableField{
		name:  'x'
		attrs: [
			VAttribute{
				name:    'sql'
				has_arg: true
				arg:     'int'
				kind:    .plain
			},
		]
	}) == 'x'
	assert sql_field_name(TableField{ name: 'x' }) == 'x'
}

fn test_sql_field_select_expr() {
	assert sql_field_select_expr(TableField{
		name:  'x'
		attrs: [
			VAttribute{
				name:    'sql_select'
				has_arg: true
				arg:     "'upper(x)'"
				kind:    .string
			},
		]
	}) == 'upper(x)'
	assert sql_field_select_expr(TableField{ name: 'x' }) == 'x'
	assert sql_field_select_expr(TableField{
		name:  'x'
		attrs: [
			VAttribute{
				name:    'sql'
				has_arg: true
				arg:     "'y'"
				kind:    .string
			},
		]
	}) == 'y'
}

fn test_orm_field_sql_name_and_fkey() {
	assert orm_field_sql_name(['sql: custom'], 'f') == 'custom'
	assert orm_field_sql_name(["sql: 'custom'"], 'f') == 'custom'
	assert orm_field_sql_name(['sql: int'], 'f') == 'f'
	assert orm_field_sql_name(['sql: serial'], 'f') == 'f'
	assert orm_field_sql_name(['fkey: parent_id'], 'f') == 'f'
	assert orm_field_sql_name([], 'f') == 'f'

	assert orm_field_fkey(['fkey: parent_id']) == 'parent_id'
	assert orm_field_fkey(["fkey: 'parent_id'"]) == 'parent_id'
	assert orm_field_fkey(['primary']) == ''
	assert orm_field_fkey([]) == ''
}

fn test_orm_type_name_helpers() {
	assert orm_type_name_is_time('time.Time')
	assert orm_type_name_is_time('?time.Time')
	assert !orm_type_name_is_time('int')
	assert orm_type_name_is_optional_array('?[]int')
	assert !orm_type_name_is_optional_array('[]int')
	assert !orm_type_name_is_optional_array('?int')
}

fn test_orm_field_default_and_reference_flags() {
	assert orm_field_has_default(TableField{ default_val: '1' })
	assert orm_field_has_default(TableField{
		attrs: [VAttribute{ name: 'default' }]
	})
	assert orm_field_has_default(TableField{
		attrs: [VAttribute{ name: 'orm.default' }]
	})
	assert !orm_field_has_default(TableField{})
	assert orm_field_has_reference(TableField{
		attrs: [VAttribute{ name: 'references' }]
	})
	assert orm_field_has_reference(TableField{
		attrs: [VAttribute{ name: 'orm.references' }]
	})
	assert !orm_field_has_reference(TableField{})
}

fn test_orm_sql_insert_field_initialized() {
	field := TableField{
		name:  'user_name'
		attrs: [
			VAttribute{
				name:    'sql'
				has_arg: true
				arg:     'name'
				kind:    .string
			},
		]
	}
	assert orm_sql_insert_field_initialized(field, ['*'])
	assert orm_sql_insert_field_initialized(field, ['user_name'])
	assert orm_sql_insert_field_initialized(field, ['name'])
	assert !orm_sql_insert_field_initialized(field, ['other'])
}

fn test_filter_sql_insert_default_fields() {
	meta := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'default' }]
		},
		TableField{
			name:  'owner_id'
			attrs: [VAttribute{ name: 'references' }]
		},
		TableField{
			name: 'name'
		},
	]
	data := QueryData{
		fields:      ['id', 'owner_id', 'name']
		data:        [Primitive(1), Primitive(2), Primitive('a')]
		types:       [type_idx['int'], type_idx['int'], type_string]
		kinds:       [.eq, .eq, .eq]
		is_and:      [true, true, true]
		parentheses: [[0, 2]]
		auto_fields: [2]
	}
	filtered := filter_sql_insert_default_fields(data, meta, [])
	assert filtered.fields == ['name']
	assert filtered.data == [Primitive('a')]
	assert filtered.types == [type_string]
	assert filtered.kinds == [OperationKind.eq]
	assert filtered.is_and == [true]
	assert filtered.auto_fields == [0]
	assert filtered.parentheses == [[0, 2]]

	kept := filter_sql_insert_default_fields(data, meta, ['id'])
	assert kept.fields == ['id', 'name']
	assert kept.auto_fields == [1]

	all := filter_sql_insert_default_fields(data, meta, ['*'])
	assert all.fields == ['id', 'owner_id', 'name']
}

fn test_relation_keys_and_lookup() {
	assert relation_key(Primitive(2)) == 'i:2'
	assert relation_key(Primitive(i64(2))) == 'i:2'
	assert relation_key(Primitive(i8(2))) == 'i:2'
	assert relation_key(Primitive(i16(2))) == 'i:2'
	assert relation_key(Primitive(u8(2))) == 'i:2'
	assert relation_key(Primitive(u16(2))) == 'i:2'
	assert relation_key(Primitive(u32(2))) == 'i:2'
	assert relation_key(Primitive(u64(2))) == 'u:2'
	assert relation_key(Primitive('x')) == 's:x'
	assert relation_key(Primitive(true)) == 'b:true'
	assert relation_key(Primitive(f32(1.5))) == 'f:1.5'
	assert relation_key(Primitive(f64(1.5))) == 'f:1.5'
	assert relation_key(Primitive(Null{})).starts_with('x:')

	keys := distinct_relation_keys([Primitive(1), Primitive(i64(1)), Primitive(Null{}), Primitive('a'),
		Primitive(2)])
	assert keys.len == 3
	assert keys[0] == Primitive(1)

	row := [Primitive(0), Primitive(''), Primitive(5)]
	assert relation_lookup_key(row, -1) == none
	assert relation_lookup_key(row, 3) == none
	assert relation_lookup_key(row, 0) == none
	assert relation_lookup_key(row, 1) == none
	if value := relation_lookup_key(row, 2) {
		assert value == Primitive(5)
	} else {
		assert false, 'lookup value is missing'
	}
	collected := relation_lookup_keys([[Primitive(1)], [Primitive(1)], [Primitive(Null{})],
		[Primitive('a')]], 0)
	assert collected.len == 2
}

fn test_orm_relation_lookup_key_has_value() {
	assert !orm_relation_lookup_key_has_value(Primitive(Null{}))
	assert !orm_relation_lookup_key_has_value(Primitive(''))
	assert !orm_relation_lookup_key_has_value(Primitive(0))
	assert !orm_relation_lookup_key_has_value(Primitive(f64(0)))
	assert orm_relation_lookup_key_has_value(Primitive('x'))
	assert orm_relation_lookup_key_has_value(Primitive(true))
	assert orm_relation_lookup_key_has_value(Primitive(time.Time{}))
}

fn test_primitive_scalar_conversions() {
	assert primitive_to_bool(Primitive(true))
	assert primitive_to_bool(Primitive(2))
	assert !primitive_to_bool(Primitive(0))
	assert primitive_to_int(Primitive(i8(3))) == 3
	assert primitive_to_int(Primitive(f64(2.9))) == 2
	assert primitive_to_int(Primitive(true)) == 1
	assert primitive_to_int(Primitive('x')) == 0
	assert primitive_to_f64(Primitive(true)) == 1.0
	assert primitive_to_f64(Primitive(f32(1.5))) == 1.5
	assert primitive_to_f64(Primitive('x')) == 0.0
	assert primitive_to_string(Primitive('x')) == 'x'
	assert primitive_to_string(Primitive(1)) == ''
	assert primitive_to_i64(Primitive(u32(7))) == i64(7)
	assert primitive_to_i64(Primitive('x')) == 0
}

fn test_row_primitive_conversions() {
	assert row_primitive_to_i8(Primitive(1)) == i8(1)
	assert row_primitive_to_i8(Primitive('x')) == i8(0)
	assert row_primitive_to_i16(Primitive(1)) == i16(1)
	assert row_primitive_to_int(Primitive(f64(2.9))) == 2
	assert row_primitive_to_i64(Primitive(true)) == i64(1)
	assert row_primitive_to_u8(Primitive(1)) == u8(1)
	assert row_primitive_to_u16(Primitive(1)) == u16(1)
	assert row_primitive_to_u32(Primitive(1)) == u32(1)
	assert row_primitive_to_u64(Primitive(1)) == u64(1)
	assert row_primitive_to_f32(Primitive(f64(1.5))) == f32(1.5)
	assert row_primitive_to_f64(Primitive(f32(1.5))) == f64(1.5)
	assert row_primitive_to_bool(Primitive(3))
	assert !row_primitive_to_bool(Primitive(0))
	assert row_primitive_to_string(Primitive('x')) == 'x'
	assert row_primitive_to_time(Primitive(time.Time{})) == time.Time{}
}

fn test_primitive_from_field_value_and_primary_helpers() {
	assert primitive_from_field_value(1) == Primitive(1)
	assert primitive_from_field_value(true) == Primitive(true)
	assert primitive_from_field_value('x') == Primitive('x')
	assert primitive_from_field_value(f32(1.5)) == Primitive(f32(1.5))
	assert primitive_from_field_value(u64(3)) == Primitive(u64(3))
	assert primitive_from_field_value(time.Time{}) == Primitive(time.Time{})
	assert primitive_from_field_value(MetaStatus.second) == Primitive(i64(1))
	assert primitive_from_field_value(MetaEmbedded{}) == Primitive(Null{})

	value := MetaPrimaryModel{
		id:   3
		name: 'x'
	}
	assert v_sql_struct_primary_primitive(value) == Primitive(3)
	assert v_sql_optional_struct_primary_primitive[MetaPrimaryModel](value) == Primitive(3)
	assert v_sql_optional_struct_primary_primitive[MetaPrimaryModel](none) == Primitive(Null{})
	assert field_primitive_by_sql_name(value, 'id') == Primitive(3)
	assert field_primitive_by_sql_name(value, 'user_id') == Primitive(0)
	assert field_primitive_by_sql_name(value, 'missing') == Primitive(Null{})
}

fn test_set_field_from_primitive() {
	mut value := MetaPrimaryModel{}
	set_field_from_primitive(mut value, 'id', Primitive(7))
	assert value.id == 7
	set_field_from_primitive(mut value, 'name', Primitive('n'))
	assert value.name == 'n'
	set_field_from_primitive(mut value, 'optional', Primitive(9))
	assert value.optional == ?int(9)
	set_field_from_primitive(mut value, 'optional', Primitive(Null{}))
	assert value.optional == none
	set_field_from_primitive(mut value, 'uid', Primitive(11))
	assert value.uid == 11
	set_field_from_primitive(mut value, 'missing', Primitive(1))
	set_field_from_primitive(mut value, 'id', Primitive(Null{}))
	assert value.id == 7
}

fn test_normalize_primitive_argument_variants() {
	leaf := Primitive(1)
	values := [
		Primitive([true]),
		Primitive([f32(1)]),
		Primitive([f64(1)]),
		Primitive([i8(1)]),
		Primitive([i16(1)]),
		Primitive([1]),
		Primitive([i64(1)]),
		Primitive([u8(1)]),
		Primitive([u16(1)]),
		Primitive([u32(1)]),
		Primitive([u64(1)]),
		Primitive(['x']),
		Primitive([time.Time{}]),
		Primitive([InfixType{
			right: &leaf
		}]),
	]
	for value in values {
		normalized := normalize_primitive_argument(value)
		assert normalized is []Primitive, 'array value was not normalized'
	}
	raw := [Primitive(1)]
	assert normalize_primitive_argument(Primitive(raw)) == Primitive(raw)
	assert normalize_primitive_argument(Primitive(1)) == Primitive(1)
	normalized_args := normalize_primitive_arguments([Primitive([1]), Primitive(2)])
	assert normalized_args.len == 2
	assert normalized_args[0] is []Primitive
}

struct ConditionModel {
	a int
	b int
	c int
	d string
	e string
	f ?string
	g int
	h int
	i int
}

fn test_parse_query_conditions_supports_every_operator() {
	meta := struct_meta[ConditionModel]()
	table := table_from_struct_meta('ConditionModel', meta, [])
	mut where := QueryData{}
	parse_query_conditions('a != ? AND b <> ? AND c <= ? AND d LIKE ? AND e ILIKE ? AND f IS NOT NULL AND g NOT IN ? AND h = ? OR i >= ?', [
		Primitive(1),
		Primitive(2),
		Primitive(3),
		Primitive('l'),
		Primitive('i'),
		Primitive([1, 2]),
		Primitive(4),
		Primitive(5),
	], meta, meta.map(sql_field_name(it)), table, 'test', mut where)!
	assert where.kinds == [OperationKind.neq, OperationKind.neq, OperationKind.le,
		OperationKind.orm_like, OperationKind.orm_ilike, OperationKind.is_not_null,
		OperationKind.not_in, OperationKind.eq, OperationKind.ge]
	assert where.fields.len == 9
	assert where.data.len == 8
	assert where.is_and == [true, true, true, true, true, true, true, false]
}

fn test_parse_query_conditions_and_or_shorthand() {
	meta := struct_meta[ConditionModel]()
	table := table_from_struct_meta('ConditionModel', meta, [])
	mut where := QueryData{}
	parse_query_conditions('a = ? && b = ? || c = ?', [Primitive(1), Primitive(2), Primitive(3)],
		meta, meta.map(sql_field_name(it)), table, 'test', mut where)!
	assert where.fields == ['a', 'b', 'c']
	assert where.is_and == [true, false]
}

struct InvoiceConditionModel {
	invoice_no int @[sql: 'INVOICE_NO']
}

fn test_parse_query_conditions_accepts_column_names_starting_with_in() {
	meta := struct_meta[InvoiceConditionModel]()
	table := table_from_struct_meta('InvoiceConditionModel', meta, [])
	mut where := QueryData{}
	parse_query_conditions('INVOICE_NO = ?', [Primitive(5)], meta, meta.map(sql_field_name(it)),
		table, 'test', mut where)!
	assert where.fields == ['INVOICE_NO']
	assert where.kinds == [OperationKind.eq]
	assert where.data == [Primitive(5)]
}

fn test_prepare_query_fills_fields_exprs_and_types() {
	meta := struct_meta[MetaModel]()
	table := table_from_struct_meta('MetaModel', meta, [])
	mut config := SelectConfig{
		table: table
	}
	prepare_query(meta, QueryData{}, '', 'test', mut config)!
	assert 'values' !in config.fields
	assert 'optional_values' !in config.fields
	assert config.fields.len == config.select_exprs.len
	assert config.fields.len == config.types.len
	assert config.select_exprs[config.fields.index('custom_name')] == 'custom_name'

	mut selected := SelectConfig{
		table:  table
		fields: ['custom_name']
	}
	prepare_query(meta, QueryData{}, '', 'test', mut selected)!
	assert selected.select_exprs == ['custom_name']
	assert selected.types == [type_string]

	if _ := prepare_query(meta, QueryData{}, 'builder failed', 'test', mut config) {
		assert false, 'builder errors must be returned'
	} else {
		assert err.msg() == 'builder failed'
	}
}
