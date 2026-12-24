module orm

import time

@[heap]
struct ScopeFakeConn {
mut:
	selects     int
	inserts     int
	updates     int
	deletes     int
	creates     int
	drops       int
	executes    int
	last_config SelectConfig
	last_where  QueryData
	last_data   QueryData
}

fn (mut c ScopeFakeConn) select(config SelectConfig, data QueryData, where QueryData) ![][]Primitive {
	c.selects++
	c.last_config = config
	c.last_where = where
	return [][]Primitive{}
}

fn (mut c ScopeFakeConn) insert(table Table, data QueryData) ! {
	c.inserts++
	c.last_data = data
}

fn (mut c ScopeFakeConn) update(table Table, data QueryData, where QueryData) ! {
	c.updates++
	c.last_data = data
	c.last_where = where
}

fn (mut c ScopeFakeConn) delete(table Table, where QueryData) ! {
	c.deletes++
	c.last_where = where
}

fn (mut c ScopeFakeConn) create(table Table, fields []TableField) ! {
	c.creates++
}

fn (mut c ScopeFakeConn) drop(table Table) ! {
	c.drops++
}

fn (mut c ScopeFakeConn) last_id() int {
	return 42
}

fn (mut c ScopeFakeConn) execute(query string) ![]Row {
	c.executes++
	return []Row{}
}

@[heap]
struct ScopePlanFakeConn {
	ScopeFakeConn
mut:
	plans int
}

fn (mut c ScopePlanFakeConn) select_plan(config SelectConfig, plan &SqlQuery) ![][]Primitive {
	c.plans++
	return [][]Primitive{}
}

fn scope_test_table() Table {
	return Table{
		name:    'users'
		fields:  ['id', 'tenant']
		columns: ['id', 'tenant_id']
	}
}

fn test_table_field_to_column_map() {
	m := table_field_to_column_map(Table{
		fields:  ['a', 'b']
		columns: ['x', 'y']
	})
	assert m['a'] == 'x'
	assert m['b'] == 'y'
	assert table_field_to_column_map(Table{
		fields: ['a']
	}).len == 0
	assert table_field_to_column_map(Table{
		fields:  ['a']
		columns: ['x', 'y']
	}).len == 0
}

fn test_table_ignores_data_scope_attribute() {
	assert table_ignores_data_scope(new_table('t', [VAttribute{ name: 'unscoped' }]))
	assert table_ignores_data_scope(new_table('t', [VAttribute{ name: 'orm.unscoped' }]))
	assert !table_ignores_data_scope(new_table('t', []))
}

fn test_apply_data_scope_appends_resolved_filter() {
	where := QueryData{
		fields: ['id']
		data:   [Primitive(1)]
		kinds:  [.eq]
	}
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(7)
				mode:  .dynamic
			},
		]
	}
	scoped := apply_data_scope(scope, scope_test_table(), where, [], false)!
	assert scoped.fields == ['id', 'tenant_id']
	assert scoped.kinds == [OperationKind.eq, OperationKind.eq]
	assert scoped.is_and == [true]
	assert scoped.data.len == 2
	assert (scoped.data[1] as int) == 7
	// Only the scope filter's bind type is appended; the original where had no types.
	assert scoped.types.len == 1
	assert scoped.types[0] == type_idx['int']
	// The original query data is not modified.
	assert where.fields == ['id']
}

fn test_apply_data_scope_noop_paths() {
	where := QueryData{
		fields: ['id']
	}
	disabled := apply_data_scope(DataScope{
		enabled: false
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(1)
				mode:  .dynamic
			},
		]
	}, scope_test_table(), where, [], false)!
	assert disabled.fields == ['id']
	no_filters := apply_data_scope(DataScope{}, scope_test_table(), where, [], false)!
	assert no_filters.fields == ['id']
	unscoped_table := new_table('users', [VAttribute{ name: 'unscoped' }])
	kept := apply_data_scope(DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(1)
				mode:  .dynamic
			},
		]
	}, unscoped_table, where, [], false)!
	assert kept.fields == ['id']
}

fn test_apply_data_scope_wraps_original_where_in_parentheses() {
	where := QueryData{
		fields: ['id', 'name']
		data:   [Primitive(1), Primitive('a')]
		kinds:  [.eq, .eq]
		is_and: [true]
	}
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(2)
				mode:  .dynamic
			},
		]
	}
	scoped := apply_data_scope(scope, scope_test_table(), where, [], false)!
	assert scoped.parentheses == [[0, 1]]
	assert scoped.fields == ['id', 'name', 'tenant_id']
}

fn test_apply_data_scope_filter_validation_errors() {
	table := scope_test_table()
	unset := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(1)
			},
		]
	}
	if _ := apply_data_scope(unset, table, QueryData{}, [], false) {
		assert false, 'unset mode must fail'
	} else {
		assert err.msg().contains('QueryFilter.mode must be explicitly set')
	}
	empty_field := DataScope{
		filters: [
			QueryFilter{
				value: Primitive(1)
				mode:  .dynamic
			},
		]
	}
	if _ := apply_data_scope(empty_field, table, QueryData{}, [], false) {
		assert false, 'empty field must fail'
	} else {
		assert err.msg().contains('dynamic filter field must not be empty')
	}
	in_scalar := DataScope{
		filters: [
			QueryFilter{
				field:    'tenant'
				value:    Primitive(1)
				operator: .in
				mode:     .dynamic
			},
		]
	}
	if _ := apply_data_scope(in_scalar, table, QueryData{}, [], false) {
		assert false, 'IN with a scalar must fail'
	} else {
		assert err.msg().contains('requires a non-empty array value')
	}
	eq_array := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive([1, 2])
				mode:  .dynamic
			},
		]
	}
	if _ := apply_data_scope(eq_array, table, QueryData{}, [], false) {
		assert false, '= with an array must fail'
	} else {
		assert err.msg().contains('requires a scalar value')
	}
}

fn test_apply_data_scope_skips_and_static_filters() {
	where := QueryData{
		fields: ['id']
	}
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(1)
				mode:  .static
			},
			QueryFilter{
				field: 'tenant'
				value: Primitive(2)
				mode:  .dynamic
			},
		]
	}
	skipped := apply_data_scope(scope, scope_test_table(), where, ['tenant'], false)!
	assert skipped.fields == ['id']
	static_only := apply_data_scope(DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(1)
				mode:  .static
			},
		]
	}, scope_test_table(), where, [], false)!
	assert static_only.fields == ['id']
	unknown_field := apply_data_scope(scope, scope_test_table(), where, [], false)!
	assert unknown_field.fields == ['id', 'tenant_id']
}

fn test_apply_data_scope_without_metadata_uses_field_name() {
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant_id'
				value: Primitive(1)
				mode:  .dynamic
			},
		]
	}
	scoped := apply_data_scope(scope, new_table('users', []), QueryData{}, [], false)!
	assert scoped.fields == ['tenant_id']
}

fn test_apply_data_scope_operators_and_join_qualification() {
	table := scope_test_table()
	in_scope := DataScope{
		filters: [
			QueryFilter{
				field:    'id'
				value:    Primitive([1, 2])
				operator: .in
				mode:     .dynamic
			},
		]
	}
	in_result := apply_data_scope(in_scope, table, QueryData{}, [], false)!
	assert in_result.fields == ['id']
	assert in_result.kinds == [OperationKind.in]
	assert in_result.data.len == 1

	null_scope := DataScope{
		filters: [
			QueryFilter{
				field:    'tenant'
				operator: .is_null
				mode:     .dynamic
			},
		]
	}
	null_result := apply_data_scope(null_scope, table, QueryData{}, [], false)!
	assert null_result.fields == ['tenant_id']
	assert null_result.kinds == [OperationKind.is_null]
	assert null_result.data.len == 0

	joined := apply_data_scope(in_scope, table, QueryData{}, [], true)!
	assert joined.fields == ['users::v_orm_table::id']
}

fn test_apply_data_scope_insert_filters() {
	table := scope_test_table()
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(9)
				mode:  .dynamic
			},
		]
	}
	existing := apply_data_scope_insert(scope, table, QueryData{
		fields: ['tenant_id', 'name']
		data:   [Primitive(0), Primitive('a')]
		types:  [type_idx['int'], type_string]
	}, [])!
	assert existing.fields == ['tenant_id', 'name']
	assert (existing.data[0] as int) == 9
	assert existing.types[0] == type_idx['int']

	appended := apply_data_scope_insert(scope, table, QueryData{
		fields: ['name']
		data:   [Primitive('a')]
	}, [])!
	assert appended.fields == ['name', 'tenant_id']
	assert appended.data.len == 2

	static_scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(9)
				mode:  .static
			},
		]
	}
	unchanged := apply_data_scope_insert(static_scope, table, QueryData{
		fields: ['name']
		data:   [Primitive('a')]
	}, [])!
	assert unchanged.fields == ['name']

	null_scope := DataScope{
		filters: [
			QueryFilter{
				field:    'tenant'
				operator: .is_null
				mode:     .dynamic
			},
		]
	}
	null_result := apply_data_scope_insert(null_scope, table, QueryData{
		fields: ['name']
		data:   [Primitive('a')]
	}, [])!
	assert null_result.fields == ['name']
}

fn test_apply_data_scope_insert_validation_errors() {
	table := scope_test_table()
	non_eq := DataScope{
		filters: [
			QueryFilter{
				field:    'tenant'
				value:    Primitive(1)
				operator: .gt
				mode:     .dynamic
			},
		]
	}
	if _ := apply_data_scope_insert(non_eq, table, QueryData{}, []) {
		assert false, 'non-eq INSERT filter must fail'
	} else {
		assert err.msg().contains('cannot be applied to INSERT')
	}
	if _ := apply_data_scope_insert(DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(1)
			},
		]
	}, table, QueryData{}, []) {
		assert false, 'unset INSERT filter must fail'
	}
	if _ := apply_data_scope_insert(DataScope{
		filters: [
			QueryFilter{
				value: Primitive(1)
				mode:  .dynamic
			},
		]
	}, table, QueryData{}, []) {
		assert false, 'empty INSERT filter field must fail'
	}
}

fn test_apply_data_scope_insert_batch_rows() {
	table := scope_test_table()
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(5)
				mode:  .dynamic
			},
		]
	}
	// The scope field is already an original column: the per-row values are replaced.
	existing := apply_data_scope_insert(scope, table, QueryData{
		fields:     ['name', 'tenant_id']
		data:       [Primitive('a'), Primitive(1), Primitive('b'), Primitive(2)]
		types:      [type_string, type_idx['int'], type_string, type_idx['int']]
		batch_rows: 2
	}, [])!
	assert existing.fields == ['name', 'tenant_id']
	assert existing.data.len == 4
	assert (existing.data[1] as int) == 5
	assert (existing.data[3] as int) == 5

	// A scope field appended after the originals is repeated once per row at the end.
	appended := apply_data_scope_insert(scope, table, QueryData{
		fields:     ['name']
		data:       [Primitive('a'), Primitive('b')]
		types:      [type_string, type_string]
		batch_rows: 2
	}, [])!
	assert appended.fields == ['name', 'tenant_id']
	assert appended.data.len == 4
	assert appended.data[0] == Primitive('a')
	assert appended.data[1] == Primitive(5)
	assert appended.data[2] == Primitive('b')
	assert appended.data[3] == Primitive(5)
}

fn test_apply_data_scope_to_plan() {
	table := scope_test_table()
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(3)
				mode:  .dynamic
			},
		]
	}
	mut plan := new_sql_query('users')
	apply_data_scope_to_plan(scope, table, &plan, [])!
	if w := plan.where {
		assert w.kind == .predicate
		assert w.field == 'tenant_id'
		assert w.op == .eq
	} else {
		assert false, 'plan where was not set'
	}

	mut existing := new_sql_query('users')
	existing.where_expr(sql_predicate('id', .eq, Primitive(1)))
	apply_data_scope_to_plan(scope, table, &existing, [])!
	if w := existing.where {
		assert w.kind == .and
		assert w.children.len == 2
	} else {
		assert false, 'plan where was not combined'
	}

	mut in_plan := new_sql_query('users')
	apply_data_scope_to_plan(DataScope{
		filters: [
			QueryFilter{
				field:    'id'
				value:    Primitive([1, 2])
				operator: .in
				mode:     .dynamic
			},
		]
	}, table, &in_plan, [])!
	if w := in_plan.where {
		assert w.kind == .in_values
		assert w.values.len == 2
	} else {
		assert false, 'IN plan where was not set'
	}

	mut null_plan := new_sql_query('users')
	apply_data_scope_to_plan(DataScope{
		filters: [
			QueryFilter{
				field:    'tenant'
				operator: .is_null
				mode:     .dynamic
			},
		]
	}, table, &null_plan, [])!
	if w := null_plan.where {
		assert w.op == .is_null
	} else {
		assert false, 'IS NULL plan where was not set'
	}

	mut joined_plan := new_sql_query('users')
	joined_plan.join_from(.inner, SqlFromItem{ table: 'pets' }, sql_raw('1 = 1'))
	apply_data_scope_to_plan(scope, table, &joined_plan, [])!
	if w := joined_plan.where {
		assert w.field == 'users::v_orm_table::tenant_id'
	} else {
		assert false, 'joined plan where was not set'
	}

	mut kept := new_sql_query('users')
	apply_data_scope_to_plan(scope, new_table('users', [VAttribute{ name: 'unscoped' }]),
		&kept, [])!
	assert kept.where == none
	apply_data_scope_to_plan(scope, table, &kept, ['tenant'])!
	assert kept.where == none
	apply_data_scope_to_plan(DataScope{}, table, &kept, [])!
	assert kept.where == none
}

fn test_apply_data_scope_to_plan_errors() {
	table := scope_test_table()
	mut plan := new_sql_query('users')
	if _ := apply_data_scope_to_plan(DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(1)
			},
		]
	}, table, &plan, []) {
		assert false, 'unset plan filter must fail'
	} else {
		assert err.msg().contains('QueryFilter.mode must be explicitly set')
	}
	if _ := apply_data_scope_to_plan(DataScope{
		filters: [
			QueryFilter{
				field:    'tenant'
				value:    Primitive(1)
				operator: .in
				mode:     .dynamic
			},
		]
	}, table, &plan, []) {
		assert false, 'invalid plan filter value must fail'
	} else {
		assert err.msg().contains('requires a non-empty array value')
	}
}

fn test_db_wrapper_applies_scope_and_forwards_calls() {
	mut conn := &ScopeFakeConn{}
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(3)
				mode:  .dynamic
			},
		]
	}
	mut db := new_db(conn, scope)
	table := scope_test_table()
	db.select(SelectConfig{ table: table }, QueryData{}, QueryData{})!
	assert conn.selects == 1
	assert conn.last_where.fields == ['tenant_id']
	assert conn.last_config.has_where

	mut unscoped_db := db.unscoped()
	unscoped_db.select(SelectConfig{ table: table }, QueryData{}, QueryData{})!
	assert conn.last_where.fields.len == 0

	mut skipped_db := db.unscoped('tenant')
	skipped_db.select(SelectConfig{ table: table }, QueryData{}, QueryData{})!
	assert conn.last_where.fields.len == 0

	db.insert(table, QueryData{
		fields: ['name']
		data:   [Primitive('a')]
	})!
	assert conn.inserts == 1
	assert conn.last_data.fields == ['name', 'tenant_id']

	db.update(table, QueryData{
		fields: ['name']
		data:   [Primitive('b')]
	}, QueryData{})!
	assert conn.updates == 1
	assert conn.last_where.fields == ['tenant_id']

	db.delete(table, QueryData{})!
	assert conn.deletes == 1
	assert conn.last_where.fields == ['tenant_id']

	db.create(table, [])!
	db.drop(table)!
	assert conn.creates == 1
	assert conn.drops == 1
	assert db.last_id() == 42
	db.execute('SELECT 1')!
	assert conn.executes == 1
}

fn test_db_select_plan_requires_plan_connection() {
	mut conn := &ScopeFakeConn{}
	mut db := new_db(conn, DataScope{})
	plan := new_sql_query('users')
	if _ := db.select_plan(SelectConfig{ table: scope_test_table() }, &plan) {
		assert false, 'select_plan must fail without a PlanConnection'
	} else {
		assert err.msg() == 'orm: full-SQL plan requires a PlanConnection (underlying connection does not support select_plan)'
	}
}

fn test_db_select_plan_applies_scope() {
	mut conn := &ScopePlanFakeConn{}
	scope := DataScope{
		filters: [
			QueryFilter{
				field: 'tenant'
				value: Primitive(4)
				mode:  .dynamic
			},
		]
	}
	mut db := new_db(conn, scope)
	mut plan := new_sql_query('users')
	db.select_plan(SelectConfig{ table: scope_test_table() }, &plan)!
	assert conn.plans == 1
	if w := plan.where {
		assert w.field == 'tenant_id'
	} else {
		assert false, 'select_plan did not apply the scope'
	}

	mut skipped := new_sql_query('users')
	mut skipped_db := db.unscoped()
	skipped_db.select_plan(SelectConfig{ table: scope_test_table() }, &skipped)!
	assert skipped.where == none
}

fn test_primitive_array_len_and_is_array() {
	assert primitive_array_len(Primitive([Primitive(1)])) == 1
	assert primitive_array_len(Primitive([true])) == 1
	assert primitive_array_len(Primitive([f32(1)])) == 1
	assert primitive_array_len(Primitive([f64(1)])) == 1
	assert primitive_array_len(Primitive([i16(1)])) == 1
	assert primitive_array_len(Primitive([i64(1)])) == 1
	assert primitive_array_len(Primitive([i8(1)])) == 1
	assert primitive_array_len(Primitive([1])) == 1
	assert primitive_array_len(Primitive(['x'])) == 1
	assert primitive_array_len(Primitive([time.Time{}])) == 1
	assert primitive_array_len(Primitive([u16(1)])) == 1
	assert primitive_array_len(Primitive([u32(1)])) == 1
	assert primitive_array_len(Primitive([u64(1)])) == 1
	assert primitive_array_len(Primitive([u8(1)])) == 1
	infix_leaf := Primitive(1)
	assert primitive_array_len(Primitive([InfixType{
		right: &infix_leaf
	}])) == 1
	assert primitive_array_len(Primitive(1)) == -1
	assert primitive_array_len(Primitive(Null{})) == -1
	assert primitive_is_array(Primitive(['x']))
	assert !primitive_is_array(Primitive('x'))
}

fn test_primitive_to_values_list() {
	values := primitive_to_values_list(Primitive([1, 2]))!
	assert values.len == 2
	assert (values[0] as int) == 1
	all := primitive_to_values_list(Primitive([true]))!
	assert all.len == 1
	if _ := primitive_to_values_list(Primitive([]int{})) {
		assert false, 'empty arrays must fail'
	} else {
		assert err.msg().contains('requires a non-empty array value')
	}
	if _ := primitive_to_values_list(Primitive(1)) {
		assert false, 'scalars must fail'
	} else {
		assert err.msg().contains('requires a non-empty array value')
	}
}
