module orm

import time

fn test_should_skip_insert_auto_field_for_zero_values() {
	assert should_skip_insert_auto_field(Primitive(Null{}))
	assert should_skip_insert_auto_field(Primitive(''))
	assert should_skip_insert_auto_field(Primitive(i8(0)))
	assert should_skip_insert_auto_field(Primitive(i16(0)))
	assert should_skip_insert_auto_field(Primitive(0))
	assert should_skip_insert_auto_field(Primitive(i64(0)))
	assert should_skip_insert_auto_field(Primitive(u8(0)))
	assert should_skip_insert_auto_field(Primitive(u16(0)))
	assert should_skip_insert_auto_field(Primitive(u32(0)))
	assert should_skip_insert_auto_field(Primitive(u64(0)))
	assert should_skip_insert_auto_field(Primitive(f32(0)))
	assert should_skip_insert_auto_field(Primitive(f64(0)))
	assert should_skip_insert_auto_field(Primitive(time.Time{}))
	assert should_skip_insert_auto_field(Primitive(false))

	assert !should_skip_insert_auto_field(Primitive('x'))
	assert !should_skip_insert_auto_field(Primitive(1))
	assert !should_skip_insert_auto_field(Primitive(true))
	assert !should_skip_insert_auto_field(Primitive([1, 2]))
}

fn test_prepare_insert_query_data_filters_auto_fields() {
	prepared := prepare_insert_query_data(QueryData{
		fields:      ['id', 'name']
		data:        [Primitive(Null{}), Primitive('a')]
		types:       [type_idx['int'], type_string]
		kinds:       [.eq, .eq]
		auto_fields: [0]
	})
	assert prepared.fields == ['name']
	assert prepared.data == [Primitive('a')]
	assert prepared.types == [type_string]
	assert prepared.kinds == [OperationKind.eq]
	assert prepared.auto_fields.len == 0

	kept := prepare_insert_query_data(QueryData{
		fields:      ['id', 'name']
		data:        [Primitive(7), Primitive('a')]
		auto_fields: [0]
	})
	assert kept.fields == ['id', 'name']
	assert kept.auto_fields == [0]
}

fn test_prepare_insert_query_data_keeps_fields_without_data() {
	prepared := prepare_insert_query_data(QueryData{
		fields:      ['a', 'b']
		data:        [Primitive(5)]
		types:       [type_idx['int']]
		kinds:       [.eq]
		auto_fields: [1]
	})
	assert prepared.fields == ['a', 'b']
	assert prepared.data.len == 1
	assert prepared.types.len == 1
	assert prepared.kinds.len == 1
	assert prepared.auto_fields == [1]
}

fn test_build_upsert_where_groups() {
	data := QueryData{
		fields: ['id', 'tenant', 'name']
		data:   [Primitive(1), Primitive('t'), Primitive('n')]
	}
	where := build_upsert_where(data, [['id'], ['tenant', 'name']])!
	assert where.fields == ['id', 'tenant', 'name']
	assert where.kinds == [OperationKind.eq, OperationKind.eq, OperationKind.eq]
	assert where.is_and == [false, true]
	assert where.parentheses == [[1, 2]]

	single := build_upsert_where(data, [['id']])!
	assert single.fields == ['id']
	assert single.is_and.len == 0
	assert single.parentheses.len == 0
}

fn test_build_upsert_where_errors() {
	if _ := build_upsert_where(QueryData{ fields: ['id'] }, [['missing']]) {
		assert false, 'missing conflict field must fail'
	} else {
		assert err.msg() == 'build_upsert_where(): missing conflict field `missing` in upsert data'
	}
	if _ := build_upsert_where(QueryData{ fields: ['id'] }, [['id']]) {
		assert false, 'missing conflict value must fail'
	} else {
		assert err.msg() == 'build_upsert_where(): missing conflict value for `id` in upsert data'
	}
}

fn test_upsert_conflict_groups_filters_unknown_and_empty_groups() {
	data := QueryData{
		fields: ['id', 'name']
	}
	groups := upsert_conflict_groups(data, [['id'], [], ['missing'], ['name', 'id']])
	assert groups == [['id'], ['name', 'id']]
	assert upsert_conflict_groups(data, [['missing']]).len == 0
}

fn test_prepare_upsert_valid_and_invalid() {
	data := QueryData{
		fields: ['id', 'name']
		data:   [Primitive(1), Primitive('a')]
	}
	valid := prepare_upsert(data, [['id']])
	assert valid.valid
	assert valid.where.fields == ['id']
	assert valid.insert_data.fields == ['id', 'name']

	unknown := prepare_upsert(data, [['missing']])
	assert !unknown.valid
	assert unknown.insert_data.fields == ['id', 'name']

	missing_value := prepare_upsert(QueryData{
		fields: ['id']
	}, [['id']])
	assert !missing_value.valid
}

fn test_upsert_count_conversions() {
	assert upsert_count([]) == 0
	assert upsert_count([[]Primitive{}]) == 0
	assert upsert_count([[Primitive(Null{})]]) == 0
	assert upsert_count([[Primitive(3)]]) == 3
	assert upsert_count([[Primitive(i64(4))]]) == 4
	assert upsert_count([[Primitive(u64(5))]]) == 5
	assert upsert_count([[Primitive('6')]]) == 0
}

fn test_upsert_error_messages() {
	table := new_table('users', [])
	upsert_missing_conflict_error(table) or {
		assert err.msg() == 'upsert(): table `users` needs at least one primary or unique field with a concrete value'
		return
	}
	assert false, 'expected the missing conflict error'
}

fn test_upsert_ambiguous_error_message() {
	table := new_table('users', [])
	upsert_ambiguous_error(table) or {
		assert err.msg() == 'upsert(): upsert on table `users` matched multiple rows'
		return
	}
	assert false, 'expected the ambiguous upsert error'
}

fn infix_test_value() Primitive {
	leaf := Primitive(9)
	return InfixType{
		name:     'count'
		operator: .mul
		right:    &leaf
	}
}

fn test_primitive_type_maps_values_to_type_indexes() {
	assert primitive_type(Primitive(true)) == type_idx['bool']
	assert primitive_type(Primitive(i8(1))) == type_idx['i8']
	assert primitive_type(Primitive(i16(1))) == type_idx['i16']
	assert primitive_type(Primitive(1)) == type_idx['int']
	assert primitive_type(Primitive(i64(1))) == type_idx['i64']
	assert primitive_type(Primitive(u8(1))) == type_idx['u8']
	assert primitive_type(Primitive(u16(1))) == type_idx['u16']
	assert primitive_type(Primitive(u32(1))) == type_idx['u32']
	assert primitive_type(Primitive(u64(1))) == type_idx['u64']
	assert primitive_type(Primitive(f32(1))) == type_idx['f32']
	assert primitive_type(Primitive(f64(1))) == type_idx['f64']
	assert primitive_type(Primitive('x')) == type_string
	assert primitive_type(Primitive(time.Time{})) == time_
	assert primitive_type(Primitive(Null{})) == type_idx['int']
	assert primitive_type(infix_test_value()) == type_idx['int']
	assert primitive_type(Primitive([]Primitive{})) == type_idx['int']
	assert primitive_type(Primitive([Primitive(1)])) == type_idx['int']
	assert primitive_type(Primitive([]bool{})) == type_idx['int']
	assert primitive_type(Primitive([true])) == type_idx['bool']
	assert primitive_type(Primitive([]f32{})) == type_idx['int']
	assert primitive_type(Primitive([f32(1)])) == type_idx['f32']
	assert primitive_type(Primitive([]f64{})) == type_idx['int']
	assert primitive_type(Primitive([f64(1)])) == type_idx['f64']
	assert primitive_type(Primitive([]i16{})) == type_idx['int']
	assert primitive_type(Primitive([i16(1)])) == type_idx['i16']
	assert primitive_type(Primitive([]i64{})) == type_idx['int']
	assert primitive_type(Primitive([i64(1)])) == type_idx['i64']
	assert primitive_type(Primitive([]i8{})) == type_idx['int']
	assert primitive_type(Primitive([i8(1)])) == type_idx['i8']
	assert primitive_type(Primitive([]int{})) == type_idx['int']
	assert primitive_type(Primitive([1])) == type_idx['int']
	assert primitive_type(Primitive([]string{})) == type_idx['int']
	assert primitive_type(Primitive(['x'])) == type_string
	assert primitive_type(Primitive([]time.Time{})) == type_idx['int']
	assert primitive_type(Primitive([time.Time{}])) == time_
	assert primitive_type(Primitive([]u16{})) == type_idx['int']
	assert primitive_type(Primitive([u16(1)])) == type_idx['u16']
	assert primitive_type(Primitive([]u32{})) == type_idx['int']
	assert primitive_type(Primitive([u32(1)])) == type_idx['u32']
	assert primitive_type(Primitive([]u8{})) == type_idx['int']
	assert primitive_type(Primitive([u8(1)])) == type_idx['u8']
	assert primitive_type(Primitive([]InfixType{})) == type_idx['int']
	leaf := Primitive(1)
	assert primitive_type(Primitive([InfixType{
		right: &leaf
	}])) == type_idx['int']
}

fn test_tenant_filter_primitive_type_matches_field_types() {
	assert tenant_filter_primitive_type(Primitive(true)) == type_idx['bool']
	assert tenant_filter_primitive_type(Primitive(i8(1))) == type_idx['i8']
	assert tenant_filter_primitive_type(Primitive(i16(1))) == type_idx['i16']
	assert tenant_filter_primitive_type(Primitive(1)) == type_idx['int']
	assert tenant_filter_primitive_type(Primitive(i64(1))) == type_idx['i64']
	assert tenant_filter_primitive_type(Primitive(u8(1))) == type_idx['u8']
	assert tenant_filter_primitive_type(Primitive(u16(1))) == type_idx['u16']
	assert tenant_filter_primitive_type(Primitive(u32(1))) == type_idx['u32']
	assert tenant_filter_primitive_type(Primitive(u64(1))) == type_idx['u64']
	assert tenant_filter_primitive_type(Primitive(f32(1))) == type_idx['f32']
	assert tenant_filter_primitive_type(Primitive(f64(1))) == type_idx['f64']
	assert tenant_filter_primitive_type(Primitive('x')) == type_string
	assert tenant_filter_primitive_type(Primitive(time.Time{})) == time_
	assert tenant_filter_primitive_type(Primitive(Null{})) == type_idx['int']
	assert tenant_filter_primitive_type(infix_test_value()) == type_idx['int']
	assert tenant_filter_primitive_type(Primitive([]Primitive{})) == type_idx['int']
	assert tenant_filter_primitive_type(Primitive([Primitive(1)])) == type_idx['int']
	assert tenant_filter_primitive_type(Primitive([]bool{})) == type_idx['int']
	assert tenant_filter_primitive_type(Primitive([true])) == type_idx['bool']
	assert tenant_filter_primitive_type(Primitive([f32(1)])) == type_idx['f32']
	assert tenant_filter_primitive_type(Primitive([f64(1)])) == type_idx['f64']
	assert tenant_filter_primitive_type(Primitive([i16(1)])) == type_idx['i16']
	assert tenant_filter_primitive_type(Primitive([i64(1)])) == type_idx['i64']
	assert tenant_filter_primitive_type(Primitive([i8(1)])) == type_idx['i8']
	assert tenant_filter_primitive_type(Primitive([1])) == type_idx['int']
	assert tenant_filter_primitive_type(Primitive(['x'])) == type_string
	assert tenant_filter_primitive_type(Primitive([time.Time{}])) == time_
	assert tenant_filter_primitive_type(Primitive([u16(1)])) == type_idx['u16']
	assert tenant_filter_primitive_type(Primitive([u32(1)])) == type_idx['u32']
	assert tenant_filter_primitive_type(Primitive([u64(1)])) == type_idx['u64']
	assert tenant_filter_primitive_type(Primitive([u8(1)])) == type_idx['u8']
	leaf := Primitive(1)
	assert tenant_filter_primitive_type(Primitive([InfixType{
		right: &leaf
	}])) == type_idx['int']
}

fn test_clone_query_data_is_deep() {
	original := QueryData{
		fields:      ['a']
		data:        [Primitive(1)]
		types:       [type_idx['int']]
		parentheses: [[0, 0]]
		kinds:       [.eq]
		auto_fields: [0]
		is_and:      [true]
		batch_rows:  2
		batch_key:   'id'
	}
	mut copy := clone_query_data(original)
	copy.fields[0] = 'b'
	copy.data[0] = Primitive(2)
	copy.parentheses[0][0] = 5
	copy.is_and[0] = false
	assert original.fields == ['a']
	assert original.data[0] == Primitive(1)
	assert original.parentheses == [[0, 0]]
	assert original.is_and == [true]
	assert copy.batch_rows == 2
	assert copy.batch_key == 'id'
}

fn test_v_sql_query_data_add() {
	base := QueryData{
		fields: ['a']
		data:   [Primitive(1)]
		kinds:  [.eq]
		is_and: [false]
	}
	added := v_sql_query_data_add(base, 'b', .in, Primitive([1, 2]), true)
	assert added.fields == ['a', 'b']
	assert added.is_and == [false, true]
	assert added.kinds == [OperationKind.eq, OperationKind.in]
	assert added.data.len == 2
	unary := v_sql_query_data_add(QueryData{}, 'c', .is_null, Primitive(Null{}), true)
	assert unary.fields == ['c']
	assert unary.data.len == 0
	assert unary.types.len == 0
	first := v_sql_query_data_add(QueryData{}, 'd', .eq, Primitive(4), true)
	assert first.is_and.len == 0
	assert first.types == [type_idx['int']]
}

fn test_v_sql_query_data_parentheses() {
	data := QueryData{
		fields: ['a', 'b', 'c']
	}
	with_par := v_sql_query_data_parentheses(data, 1)
	assert with_par.parentheses == [[1, 2]]
	assert data.parentheses.len == 0
	assert v_sql_query_data_parentheses(data, 3).parentheses.len == 0
}
