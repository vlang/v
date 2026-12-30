import orm

fn test_render_in_subquery_with_order_expr_and_limit() {
	mut inner := orm.new_sql_query('items')
	inner.items = [orm.SqlSelectItem{ field: 'id' }]
	inner.order_by = [orm.SqlOrderItem{ expr: 'RANDOM()' }]
	inner.limit = 1

	mut outer := orm.new_sql_query('items')
	outer.items = [orm.SqlSelectItem{ field: 'title' }]
	outer.where = orm.sql_in_query('id', &inner)

	sql, params := orm.render_sql_query(.sqlite, '"', false, '?', 1, outer)
	assert sql == 'SELECT "title" FROM "items" WHERE "id" IN (SELECT "id" FROM "items" ORDER BY RANDOM() LIMIT ?)', sql
	assert params.len == 1, '${params}'
	assert params[0] is int
	assert (params[0] as int) == 1
}

fn test_render_numbered_dialect_keeps_placeholder_order() {
	mut inner := orm.new_sql_query('items')
	inner.items = [orm.SqlSelectItem{ field: 'id' }]
	inner.where = orm.sql_predicate('kind', .eq, orm.Primitive('x'))
	inner.order_by = [orm.SqlOrderItem{ expr: 'RANDOM()' }]
	inner.limit = 1

	mut outer := orm.new_sql_query('items')
	outer.items = [orm.SqlSelectItem{ field: 'title' }]
	outer.where = orm.sql_and(
		orm.sql_predicate('tenant', .eq, orm.Primitive(7)),
		orm.sql_in_query('id', &inner),
	)

	sql, params := orm.render_sql_query(.pg, '"', true, '$', 1, outer)
	assert sql.contains('("tenant" = $1 AND'), sql
	assert sql.contains('"kind" = $2'), sql
	assert sql.contains('LIMIT $3'), sql
	assert params.len == 3, '${params}'
}

fn test_render_mssql_offset_fetch_bind_order() {
	mut q := orm.new_sql_query('items')
	q.items = [orm.SqlSelectItem{ field: 'id' }]
	q.limit = 5
	q.offset = 10
	sql, params := orm.render_sql_query(.vsql, '"', false, '?', 1, q)
	assert sql.ends_with('OFFSET ? ROWS FETCH FIRST ? ROWS ONLY'), sql
	assert (params[0] as int) == 10
	assert (params[1] as int) == 5
}

fn test_render_cte_union_group_by_having() {
	mut cte := orm.new_sql_query('items')
	cte.items = [orm.SqlSelectItem{ field: 'cat' }, orm.SqlSelectItem{ field: 'n' }]
	mut other := orm.new_sql_query('other')

	mut q := orm.new_sql_query('c')
	q.ctes = [orm.SqlCTE{ name: 'c', query: &cte }]
	q.items = [orm.SqlSelectItem{ field: 'cat' }]
	q.group_by = [orm.sql_raw('cat')]
	q.having = orm.sql_predicate('n', .gt, orm.Primitive(1))
	q.set_ops = [orm.SqlSetOp{ kind: .union_all, query: &other }]

	sql, params := orm.render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql.starts_with('WITH "c" AS (SELECT "cat", "n" FROM "items") SELECT "cat" FROM "c"'), sql
	assert sql.contains('GROUP BY cat'), sql
	assert sql.contains('HAVING "n" > ?'), sql
	assert sql.contains('UNION ALL SELECT * FROM "other"'), sql
	assert params.len == 1, '${params}'
}

fn test_render_exists_scalar_derived_join() {
	mut derived := orm.new_sql_query('items')
	derived.items = [orm.SqlSelectItem{ field: 'id' }]

	mut counters := orm.new_sql_query('counters')
	mut flags := orm.new_sql_query('flags')
	mut q := orm.new_sql_query('users')
	q.items = [orm.SqlSelectItem{ expr: orm.sql_scalar(&counters) }]
	q.joins = [orm.SqlJoin{
		from: orm.SqlFromItem{ query: &derived, alias: 'd' }
		on:   orm.sql_predicate('users.id', .eq, orm.Primitive(1))
	}]
	q.where = orm.sql_exists(&flags)
	sql, _ := orm.render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql.contains('FROM "users" INNER JOIN (SELECT "id" FROM "items") "d"'), sql
	assert sql.contains('EXISTS (SELECT * FROM "flags")'), sql
	assert sql.contains('(SELECT * FROM "counters")'), sql
}

fn test_tenant_filter_preserves_plan_across_executions() ! {
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.set_tenant_filter_enabled(true)
	defer {
		orm.set_tenant_filter_enabled(false)
		orm.clear_current_tenant_id()
	}
	table := orm.new_table('items', [])
	plan := orm.new_sql_query('items')
	for tenant in [12, 34] {
		orm.set_current_tenant_id(tenant)
		filtered := orm.apply_tenant_filter_to_plan(table, &plan)!
		_, params := orm.render_sql_query(.sqlite, '"', false, '?', 1, filtered)
		assert params.len == 1
		assert params[0] as int == tenant
		assert plan.where == none
	}
}

fn test_tenant_filter_rejects_union_without_metadata() ! {
	orm.set_tenant_filter_enabled(true)
	orm.set_current_tenant_id(7)
	defer {
		orm.set_tenant_filter_enabled(false)
		orm.clear_current_tenant_id()
	}
	table := orm.new_table('items', [])
	mut plan := orm.new_sql_query('items')
	plan.union(orm.new_sql_query_heap('other'), true)
	orm.apply_tenant_filter_to_plan(table, &plan) or {
		assert err.msg().contains('single-table SQL plan')
		orm.clear_current_tenant_id()
		unfiltered := orm.apply_tenant_filter_to_plan(table, &plan)!
		assert unfiltered.set_ops.len == 1
		return
	}
	assert false
}

fn test_render_mysql_in_subquery_with_limit_uses_a_derived_table() {
	mut inner := orm.new_sql_query('items')
	inner.items = [orm.SqlSelectItem{ field: 'id' }]
	inner.order_by = [orm.SqlOrderItem{ expr: 'random()' }]
	inner.limit = 1

	mut outer := orm.new_sql_query('items')
	outer.items = [orm.SqlSelectItem{ field: 'title' }]
	outer.where = orm.sql_in_query('id', &inner)

	sql, params := orm.render_sql_query(.mysql, '`', false, '?', 1, outer)
	assert sql == 'SELECT `title` FROM `items` WHERE `id` IN (SELECT * FROM (SELECT `id` FROM `items` ORDER BY RAND() LIMIT ?) AS `v_orm_in_subquery`)', sql
	assert params.len == 1, '${params}'
}

fn test_render_order_by_after_union() {
	mut q := orm.new_sql_query('a')
	q.union(orm.new_sql_query_heap('b'), false)
	q.order_by = [orm.SqlOrderItem{ expr: '"id"' }]
	q.limit = 5
	sql, params := orm.render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT * FROM "a" UNION SELECT * FROM "b" ORDER BY "id" LIMIT ?', sql
	assert params.len == 1
	assert (params[0] as int) == 5
}

fn test_render_union_all_right_limit() {
	mut a := orm.new_sql_query('a')
	mut b := orm.new_sql_query_heap('b')
	b.limit = 1
	a.union(b, true)
	a.limit = 3
	sql, params := orm.render_sql_query(.sqlite, '"', false, '?', 1, a)
	assert sql == 'SELECT * FROM "a" UNION ALL SELECT * FROM (SELECT * FROM "b" LIMIT ?) AS "v_orm_operand" LIMIT ?', sql
	assert params.len == 2
	assert (params[0] as int) == 1
	assert (params[1] as int) == 3
}

fn test_render_union_all_right_offset_without_limit() {
	mut a := orm.new_sql_query('a')
	mut b := orm.new_sql_query_heap('b')
	b.skip(1)
	a.union(b, true)
	a.limit = 3
	sql, params := orm.render_sql_query(.sqlite, '"', false, '?', 1, a)
	assert sql == 'SELECT * FROM "a" UNION ALL SELECT * FROM (SELECT * FROM "b" LIMIT -1 OFFSET ?) AS "v_orm_operand" LIMIT ?', sql
	assert params.len == 2
	assert (params[0] as int) == 1
	assert (params[1] as int) == 3
}

fn test_render_mysql_union_all_right_limit_with_duplicate_columns() {
	id := orm.SqlSelectItem{ field: 'id' }
	mut a := orm.new_sql_query('a')
	a.items = [id, id]
	mut b := orm.new_sql_query_heap('b')
	b.items = [id, id]
	b.limit = 1
	a.union(b, true)
	a.limit = 3
	sql, params := orm.render_sql_query(.mysql, '`', false, '?', 1, a)
	assert sql == 'SELECT `id`, `id` FROM `a` UNION ALL (SELECT `id`, `id` FROM `b` LIMIT ?) LIMIT ?', sql
	assert params == [orm.Primitive(1), orm.Primitive(3)]
}
