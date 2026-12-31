module orm

fn test_sql_query_builder_methods() {
	mut q := new_sql_query_heap('items')
	q.item('id').star().where_expr(sql_predicate('id', .eq, Primitive(1))).group(sql_raw('cat')).having_expr(sql_predicate('n', .gt, Primitive(1))).order('id',
		true).take(5).skip(2).distinct_rows()
	assert q.items.len == 2
	assert q.items[0].field == 'id'
	assert q.items[1].star
	assert q.where != none
	assert q.group_by.len == 1
	assert q.having != none
	assert q.order_by == [SqlOrderItem{ expr: 'id', desc: true }]
	assert q.limit == 5
	assert q.offset == 2
	assert q.distinct
}

fn test_sql_query_set_operations_and_ctes() {
	mut sub := new_sql_query_heap('other')
	sub.item('x')
	mut q := new_sql_query_heap('items')
	q.with_cte('c', sub).union(sub, false).union(sub, true).intersect(sub).except(sub)
	assert q.ctes.len == 1
	assert q.ctes[0].name == 'c'
	assert q.set_ops.len == 4
	assert q.set_ops.map(it.kind) == [SqlSetOpKind.union, SqlSetOpKind.union_all,
		SqlSetOpKind.intersect, SqlSetOpKind.except]
}

fn test_sql_from_query_and_join_from() {
	mut sub := new_sql_query_heap('pets')
	sub.item('id')
	derived := sql_from_query(sub, 'd')
	assert derived.alias == 'd'
	assert derived.query != none
	mut q := new_sql_query_heap('users')
	q.join_from(.left, derived, sql_field_eq('users.id', 'd.owner_id'))
	assert q.joins.len == 1
	assert q.joins[0].kind == .left
	assert q.joins[0].on != none
}

fn test_orm_select_gen_plan_returns_bind_data() {
	mut plan := new_sql_query('items')
	plan.item('id')
	plan.where_expr(sql_predicate('id', .eq, Primitive(3)))
	plan.take(1)
	sql, data := orm_select_gen_plan(.sqlite, '"', false, '?', 1, &plan)
	assert sql == 'SELECT "id" FROM "items" WHERE "id" = ? LIMIT ?'
	assert data.data == [Primitive(3), Primitive(1)]
}

fn test_sql_query_from_select_converts_legacy_config() {
	cfg := SelectConfig{
		table:        new_table('users', [])
		fields:       ['id', 'name']
		select_exprs: ['id', 'upper(name)']
		has_distinct: true
		has_where:    true
		has_order:    true
		order:        'id'
		order_type:   .desc
		has_limit:    true
		has_offset:   true
	}
	where := QueryData{
		fields: ['age']
		kinds:  [.gt]
		data:   [Primitive(18)]
	}
	data := QueryData{
		data: [Primitive(10), Primitive(5)]
	}
	q := sql_query_from_select(cfg, where, data)
	assert q.distinct
	assert q.items.len == 2
	assert q.items[0].field == 'id'
	assert q.items[1].field == ''
	assert q.items[1].expr != none
	assert q.order_by[0].expr == 'id'
	assert q.order_by[0].column == 'id'
	assert q.order_by[0].desc
	assert q.limit == 10
	assert q.offset == 5
	if w := q.where {
		assert w.kind == .predicate
		assert w.field == 'age'
	} else {
		assert false, 'where was not converted'
	}

	raw_order := sql_query_from_select(SelectConfig{
		table:      new_table('t', [])
		has_order:  true
		order:      'random()'
		order_type: .asc
	}, QueryData{}, QueryData{})
	assert raw_order.order_by[0].expr == 'random()'
	assert raw_order.order_by[0].column == ''
	assert !raw_order.order_by[0].desc
	assert raw_order.limit == -1
	assert raw_order.offset == -1

	i64_limit := sql_query_from_select(SelectConfig{
		table:     new_table('t', [])
		has_limit: true
	}, QueryData{}, QueryData{
		data: [Primitive(i64(7))]
	})
	assert i64_limit.limit == 7
	u64_limit := sql_query_from_select(SelectConfig{
		table:     new_table('t', [])
		has_limit: true
	}, QueryData{}, QueryData{
		data: [Primitive(u64(8))]
	})
	assert u64_limit.limit == 8
	other_limit := sql_query_from_select(SelectConfig{
		table:     new_table('t', [])
		has_limit: true
	}, QueryData{}, QueryData{
		data: [Primitive('9')]
	})
	assert other_limit.limit == 0
}

fn test_sql_expr_from_data_converts_query_data() {
	single := sql_expr_from_data(QueryData{
		fields: ['id']
		kinds:  [.eq]
		data:   [Primitive(1)]
	})
	assert single.kind == .predicate
	assert single.field == 'id'
	assert single.op == .eq

	multi := sql_expr_from_data(QueryData{
		fields: ['a', 'b']
		data:   [Primitive(1)]
	})
	assert multi.kind == .and
	assert multi.children.len == 2
	assert multi.children[0].op == .eq
	assert multi.children[1].op == .eq
	assert multi.children[1].value == Primitive(Null{})

	in_data := sql_expr_from_data(QueryData{
		fields: ['id']
		kinds:  [.in]
		data:   [Primitive([1, 2])]
	})
	assert in_data.kind == .in_values
	assert in_data.values.len == 2
}

fn test_render_basic_and_edge_expressions() {
	mut q := new_sql_query('t')
	mut sql := ''
	mut params := []Primitive{}
	sql, params = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t"'
	assert params.len == 0

	q.where = sql_raw('a = 1')
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE a = 1'

	q.where = SqlExpr{ kind: .and }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE 1 = 1'

	q.where = SqlExpr{ kind: .or }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE 1 = 1'

	q.where = SqlExpr{ kind: .not }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE 1 = 1'

	q.where = sql_not(sql_predicate('id', .eq, Primitive(1)))
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE NOT ("id" = ?)'

	q.where = sql_predicate('name', .is_null, Null{})
	sql, params = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE "name" IS NULL'
	assert params.len == 0

	q.where = sql_in_values('id', [])
	sql, params = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE 1 = 0'
	assert params.len == 0

	q.where = sql_not(sql_in_values('id', []))
	sql, params = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE NOT (1 = 0)'
	assert params.len == 0
}

fn test_sql_expr_from_data_expands_non_int_arrays() {
	where := QueryData{
		fields: ['name']
		data:   [Primitive(['a', 'b'])]
		kinds:  [.in]
	}
	mut q := new_sql_query('t')
	q.where = sql_expr_from_data(where)
	sql, params := render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE "name" IN (?, ?)', sql
	assert params.len == 2

	not_where := QueryData{
		fields: ['name']
		data:   [Primitive([Primitive('a'), Primitive('b')])]
		kinds:  [.not_in]
	}
	mut not_q := new_sql_query('t')
	not_q.where = sql_expr_from_data(not_where)
	not_sql, not_params := render_sql_query(.sqlite, '"', false, '?', 1, not_q)
	assert not_sql == 'SELECT * FROM "t" WHERE NOT ("name" IN (?, ?))', not_sql
	assert not_params.len == 2
}

fn test_render_expr_without_subquery_falls_back() {
	mut q := new_sql_query('t')
	mut sql := ''
	q.where = SqlExpr{ kind: .in_query, field: 'id' }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE "id" IN (SELECT NULL)'

	q.where = SqlExpr{ kind: .not_in_query, field: 'id' }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE "id" NOT IN (SELECT NULL)'

	q.where = SqlExpr{ kind: .eq_query, field: 'id' }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE "id" = (SELECT NULL)'

	q.where = SqlExpr{ kind: .exists }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE EXISTS (SELECT NULL)'

	q.where = SqlExpr{ kind: .scalar }
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE (SELECT NULL)'
}

fn test_render_qualified_names() {
	mut q := new_sql_query('t')
	mut sql := ''
	q.where = sql_field_eq('a.b.c', 'plain')
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE "a"."b"."c" = "plain"'

	q.where = sql_field_eq('alias.field', 'x')
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "t" WHERE "alias"."field" = "x"'
}

fn test_render_items_aliases_and_having() {
	mut q := new_sql_query('t')
	q.items = [
		SqlSelectItem{
			field: 'id'
			alias: 'ident'
		},
		SqlSelectItem{
			expr: sql_raw('count(*)')
		},
	]
	q.having = sql_predicate('n', .gt, Primitive(1))
	q.group_by = [sql_raw('id')]
	sql, params := render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT "id" AS "ident", count(*) FROM "t" GROUP BY id HAVING "n" > ?'
	assert params.len == 1
}

fn test_render_join_kinds_and_derived_from() {
	mut derived := new_sql_query('pets')
	derived.items = [SqlSelectItem{ field: 'id' }]
	mut q := new_sql_query('users')
	q.items = [SqlSelectItem{ field: 'id' }]
	q.joins << SqlJoin{
		kind: .right
		from: SqlFromItem{ table: 'a' }
		on:   sql_field_eq('users.id', 'a.user_id')
	}
	q.joins << SqlJoin{
		kind: .full
		from: SqlFromItem{
			query: &derived
		}
	}
	sql, _ := render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT "id" FROM "users" RIGHT JOIN "a" ON "users"."id" = "a"."user_id" FULL OUTER JOIN (SELECT "id" FROM "pets")', sql
}

fn test_render_set_operations_and_limit_bind_order() {
	mut sub := new_sql_query('other')
	sub.items = [SqlSelectItem{ field: 'x' }]
	sub.where = sql_predicate('x', .eq, Primitive('s'))
	mut q := new_sql_query('t')
	q.items = [SqlSelectItem{ field: 'id' }]
	q.set_ops << SqlSetOp{
		kind:  .intersect
		query: &sub
	}
	q.set_ops << SqlSetOp{
		kind:  .except
		query: &sub
	}
	q.limit = 5
	q.offset = 2
	sql, params := render_sql_query(.sqlite, '"', true, '$', 1, q)
	assert sql == 'SELECT "id" FROM "t" INTERSECT SELECT "x" FROM "other" WHERE "x" = $1 EXCEPT SELECT "x" FROM "other" WHERE "x" = $2 LIMIT $3 OFFSET $4', sql
	assert params.len == 4
}

fn test_render_order_and_vsql_limits() {
	mut q := new_sql_query('t')
	q.items = [SqlSelectItem{ field: 'id' }]
	q.order_by = [SqlOrderItem{ expr: 'random()' }]
	q.limit = 1
	mut sql := ''
	mut params := []Primitive{}
	sql, params = render_sql_query(.mysql, '`', false, '?', 1, q)
	assert sql.ends_with('ORDER BY RAND() LIMIT ?'), sql
	assert params.len == 1

	mut other := new_sql_query('t')
	other.items = [SqlSelectItem{ field: 'id' }]
	other.order_by = [SqlOrderItem{ expr: 'random()' }]
	sql, _ = render_sql_query(.sqlite, '"', false, '?', 1, other)
	assert sql.ends_with('ORDER BY random()'), sql

	mut mysql := sql_query_from_select(SelectConfig{
		table:      new_table('users', [])
		fields:     ['id']
		has_order:  true
		order:      'id'
		order_type: .desc
	}, QueryData{}, QueryData{})
	mysql_sql, _ := render_sql_query(.mysql, '`', false, '?', 1, mysql)
	assert mysql_sql == 'SELECT `id` FROM `users` ORDER BY `id` DESC', mysql_sql

	mut offset_only := new_sql_query('t')
	offset_only.items = [SqlSelectItem{ field: 'id' }]
	offset_only.offset = 3
	sql, params = render_sql_query(.vsql, '"', true, '?', 1, offset_only)
	assert sql.ends_with('OFFSET ?1 ROWS'), sql
	assert params.len == 1

	sql, params = render_sql_query(.sqlite, '"', false, '?', 1, offset_only)
	assert sql.ends_with('LIMIT -1 OFFSET ?'), sql
	assert params.len == 1

	sql, params = render_sql_query(.mysql, '`', false, '?', 1, offset_only)
	assert sql.ends_with('LIMIT 18446744073709551615 OFFSET ?'), sql
	assert params.len == 1

	mut limit_only := new_sql_query('t')
	limit_only.items = [SqlSelectItem{ field: 'id' }]
	limit_only.limit = 4
	sql, params = render_sql_query(.vsql, '"', false, '?', 1, limit_only)
	assert sql.ends_with('OFFSET 0 ROWS FETCH FIRST ? ROWS ONLY'), sql
	assert params.len == 1

	mut both := new_sql_query('t')
	both.items = [SqlSelectItem{ field: 'id' }]
	both.limit = 4
	both.offset = 3
	sql, params = render_sql_query(.vsql, '"', true, '?', 1, both)
	assert sql.ends_with('OFFSET ?1 ROWS FETCH FIRST ?2 ROWS ONLY'), sql
	assert (params[0] as int) == 3
	assert (params[1] as int) == 4
}

fn test_render_mysql_in_subquery_with_offset_only() {
	mut inner := new_sql_query('items')
	inner.items = [SqlSelectItem{ field: 'id' }]
	inner.offset = 2
	mut outer := new_sql_query('items')
	outer.items = [SqlSelectItem{ field: 'title' }]
	outer.where = sql_in_query('id', &inner)
	sql, params := render_sql_query(.mysql, '`', false, '?', 1, outer)
	assert sql == 'SELECT `title` FROM `items` WHERE `id` IN (SELECT * FROM (SELECT `id` FROM `items` LIMIT 18446744073709551615 OFFSET ?) AS `v_orm_in_subquery`)', sql
	assert params.len == 1
	assert (params[0] as int) == 2
}

fn test_apply_tenant_filter_to_plan() {
	set_tenant_filter_enabled(false)
	clear_current_tenant_id()
	plain := new_sql_query('items')
	unchanged := apply_tenant_filter_to_plan(new_table('items', []), &plain)!
	assert unchanged.where == none

	set_tenant_filter_enabled(true)
	set_current_tenant_id(5)
	defer {
		set_tenant_filter_enabled(false)
		clear_current_tenant_id()
	}
	filtered := apply_tenant_filter_to_plan(new_table('items', []), &plain)!
	sql, params := render_sql_query(.sqlite, '"', false, '?', 1, filtered)
	assert sql == 'SELECT * FROM "items" WHERE "tenant_id" = ?'
	assert params.len == 1
	assert (params[0] as int) == 5

	mut with_where := new_sql_query('items')
	with_where.where_expr(sql_predicate('id', .eq, Primitive(1)))
	combined := apply_tenant_filter_to_plan(new_table('items', []), &with_where)!
	if w := combined.where {
		assert w.kind == .and
		assert w.children.len == 2
	} else {
		assert false, 'combined where is missing'
	}

	custom_table := new_table('items', [
		VAttribute{
			name:    'tenant_field'
			has_arg: true
			arg:     'org_id'
			kind:    .string
		},
	])
	custom := apply_tenant_filter_to_plan(custom_table, &plain)!
	if w := custom.where {
		assert w.field == 'org_id'
	} else {
		assert false, 'custom tenant field was not used'
	}

	ignored_table := new_table('items', [VAttribute{ name: 'ignore_tenant_filter' }])
	ignored := apply_tenant_filter_to_plan(ignored_table, &plain)!
	assert ignored.where == none
}

fn test_apply_tenant_filter_to_plan_rejects_multiple_sources() {
	set_tenant_filter_enabled(true)
	set_current_tenant_id(1)
	defer {
		set_tenant_filter_enabled(false)
		clear_current_tenant_id()
	}
	table := new_table('items', [])
	mut joined := new_sql_query('items')
	joined.join_from(.inner, SqlFromItem{ table: 'other' }, sql_raw('1 = 1'))
	if _ := apply_tenant_filter_to_plan(table, &joined) {
		assert false, 'joined plans must be rejected'
	} else {
		assert err.msg() == 'orm: tenant filtering requires a single-table SQL plan'
	}
	mut with_item_expr := new_sql_query('items')
	with_item_expr.items = [
		SqlSelectItem{
			expr: sql_exists(new_sql_query_heap('other'))
		},
	]
	if _ := apply_tenant_filter_to_plan(table, &with_item_expr) {
		assert false, 'plans with a subquery in the select list must be rejected'
	}
	mut with_group_expr := new_sql_query('items')
	with_group_expr.group_by = [sql_exists(new_sql_query_heap('other'))]
	if _ := apply_tenant_filter_to_plan(table, &with_group_expr) {
		assert false, 'plans with a subquery in GROUP BY must be rejected'
	}
	mut with_having_expr := new_sql_query('items')
	with_having_expr.having = sql_exists(new_sql_query_heap('other'))
	if _ := apply_tenant_filter_to_plan(table, &with_having_expr) {
		assert false, 'plans with a subquery in HAVING must be rejected'
	}
}

fn test_sql_expr_from_data_preserves_filter_groups_and_parameters() {
	mut data := QueryData{
		fields: ['a', 'b', 'c', 'd', 'e']
		kinds:  [.is_null, .eq, .is_not_null, .eq, .eq]
		is_and: [false, true, false, true]
		data:   [Primitive(1), Primitive(2), Primitive(3)]
	}
	plain := sql_expr_from_data(data)
	assert plain.kind == .or
	assert plain.children.len == 3
	assert plain.children[1].kind == .and
	data.parentheses = [[0, 1], [0, 3]]
	mut q := new_sql_query('items')
	q.where = sql_expr_from_data(data)
	sql, params := render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql.contains('(((("a" IS NULL OR "b" = ?) AND "c" IS NOT NULL) OR "d" = ?) AND "e" = ?)'), sql
	assert params == data.data
}

fn test_sql_expr_from_data_preserves_not_in() {
	mut q := new_sql_query('items')
	q.where = sql_expr_from_data(QueryData{
		fields: ['id']
		kinds:  [.not_in]
		data:   [Primitive([1, 2])]
	})
	sql, params := render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql.contains('NOT ("id" IN (?, ?))'), sql
	assert params == [Primitive(1), Primitive(2)]
}

fn test_sql_query_from_select_preserves_joins_and_aggregates() {
	where := QueryData{
		fields: [table_qualified_field('orders', 'id')]
		kinds:  [.gt]
		data:   [Primitive(7)]
	}
	for kind in [AggregateKind.none, .count, .sum, .avg, .min, .max] {
		cfg := SelectConfig{
			table:           new_table('items', [])
			fields:          ['price']
			select_exprs:    [table_qualified_field('items', 'price')]
			aggregate_kind:  kind
			aggregate_field: table_qualified_field('items', 'price')
			joins:           [
				JoinConfig{
					kind:         .left
					table:        new_table('orders', [])
					on_left_col:  'order_id'
					on_right_col: 'id'
				},
				JoinConfig{
					kind:          .full_outer
					table:         new_table('customers', [])
					on_left_table: 'orders'
					on_left_col:   'customer_id'
					on_right_col:  'id'
				},
			]
			has_where:       true
		}
		plan := sql_query_from_select(cfg, where, QueryData{})
		assert plan.joins.len == 2
		assert plan.items.len == 1
		for quote in ['"', '`'] {
			sql, params := render_sql_query(.default, quote, true, '?', 1, plan)
			assert sql == orm_select_gen(cfg, quote, true, '?', 1, where).trim_right(';')
			assert params == where.data
		}
	}
}

fn test_sql_query_from_select_counts_without_fields() {
	plan := sql_query_from_select(SelectConfig{
		table:          new_table('items', [])
		aggregate_kind: .count
	}, QueryData{}, QueryData{})
	sql, params := render_sql_query(.pg, '"', false, '?', 0, plan)
	assert sql == 'SELECT COUNT(*) FROM "items"'
	assert params.len == 0
}

fn test_render_preload_order_by() {
	mut cfg := SelectConfig{
		table:      new_table('users', [])
		fields:     ['id']
		preloads:   [PreloadConfig{ table: new_table('teams', []) }]
		has_order:  true
		order:      'random()'
		order_type: .desc
	}
	random := sql_query_from_select(cfg, QueryData{}, QueryData{})
	mysql, _ := render_sql_query(.mysql, '`', false, '?', 1, random)
	assert mysql.ends_with('ORDER BY RAND() DESC'), mysql
	sqlite, _ := render_sql_query(.sqlite, '"', false, '?', 1, random)
	assert sqlite.ends_with('ORDER BY random() DESC'), sqlite

	cfg.order = 'lower(name)'
	expr := sql_query_from_select(cfg, QueryData{}, QueryData{})
	raw_sql, _ := render_sql_query(.mysql, '`', false, '?', 1, expr)
	assert raw_sql.ends_with('ORDER BY lower(name) DESC'), raw_sql

	cfg.order = 'id'
	column := sql_query_from_select(cfg, QueryData{}, QueryData{})
	column_sql, _ := render_sql_query(.mysql, '`', false, '?', 1, column)
	assert column_sql.ends_with('ORDER BY `users`.`id` DESC'), column_sql

	for name in [table_qualified_field('teams', 'id'), 'teams.id'] {
		cfg.order = name
		qualified := sql_query_from_select(cfg, QueryData{}, QueryData{})
		sql, _ := render_sql_query(.mysql, '`', false, '?', 1, qualified)
		assert sql.ends_with('ORDER BY `teams`.`id` DESC'), sql
	}
}
