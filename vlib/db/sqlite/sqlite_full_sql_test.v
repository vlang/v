// vtest build: present_sqlite3? && !sanitize-memory-clang
import db.sqlite
import orm

struct FullSqlItem {
	id    int @[primary; sql: serial]
	title string
}

fn setup_full_sql_items(mut db sqlite.DB) {
	sql db {
		create table FullSqlItem
	}!
	for title in ['alpha', 'beta', 'gamma'] {
		mut it := FullSqlItem{ title: title }
		sql db {
			insert it into FullSqlItem
		}!
	}
}

fn test_in_subquery_with_order_expr_and_limit() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem where id in (select from FullSqlItem order by random() limit 1)
	}!
	assert rows.len == 1, 'expected 1 row, got ${rows.len}'
	assert rows[0].title in ['alpha', 'beta', 'gamma']
}

fn test_count_with_subquery() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)
	sql db {
		create table FullSqlOther
	}!
	for name in ['first', 'second'] {
		row := FullSqlOther{
			name: name
		}
		sql db {
			insert row into FullSqlOther
		}!
	}

	excluded := sql db {
		select count from FullSqlItem where id !in (select id from FullSqlOther where name == 'second')
	}!
	assert excluded == 2, 'expected 2 rows, got ${excluded}'
	included := sql db {
		select count from FullSqlItem where id in (select id from FullSqlOther where name == 'second')
	}!
	assert included == 1, 'expected 1 row, got ${included}'
	grouped := sql db {
		select count from FullSqlItem group by title
	}!
	assert grouped == 3, 'expected 3 groups, got ${grouped}'
	limited := sql db {
		select count from FullSqlItem where id in (select id from FullSqlOther) order by id limit 1
	}!
	assert limited == 1, 'expected 1 limited row, got ${limited}'
	scalar := sql db {
		select title from FullSqlItem where id == (select count from FullSqlOther)
	}!
	assert scalar.len == 1 && scalar[0].title == 'beta'
	cte := sql db {
		with c as (select id from FullSqlItem) select count from c
	}!
	assert cte == 3, 'expected 3 rows through CTE, got ${cte}'
}

fn test_count_compound_query() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	all_rows := sql db {
		select count from FullSqlItem where id <= 2 union all select from FullSqlItem
	}!
	assert all_rows == 5
	unique_rows := sql db {
		select count from FullSqlItem where id <= 2 union select from FullSqlItem
	}!
	assert unique_rows == 3
	common := sql db {
		select count from FullSqlItem where id <= 2 intersect select from FullSqlItem
	}!
	assert common == 2
	remaining := sql db {
		select count from FullSqlItem except select from FullSqlItem where id <= 2
	}!
	assert remaining == 1
}

fn test_group_by_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem group by title
	}!
	assert rows.len == 3, 'expected 3 groups, got ${rows.len}'
}

fn test_union_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem where id == 1 union select title from FullSqlItem where id == 2
	}!
	assert rows.len == 2, 'expected 2 rows, got ${rows.len}'
}

fn test_having_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem group by title having id > 0
	}!
	assert rows.len == 3, 'expected 3 groups, got ${rows.len}'
}

fn test_exists_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	// EXISTS with a nested SELECT as a predicate.
	rows := sql db {
		select title from FullSqlItem where id in (select from FullSqlItem where id == 1)
	}!
	assert rows.len == 1, 'expected 1 row, got ${rows.len}'
}

fn test_scalar_subquery_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem where id = (select from FullSqlItem order by id limit 1)
	}!
	assert rows.len == 1, 'expected 1 row, got ${rows.len}'
}

fn test_cte_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		with c as (select title from FullSqlItem) select title from c
	}!
	assert rows.len == 3, 'expected 3 rows, got ${rows.len}'
}

fn test_exists_subquery_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem where exists (select from FullSqlItem where id == 1)
	}!
	assert rows.len == 3, 'expected 3 rows, got ${rows.len}'
}

fn test_derived_join_dsl() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem join (select from FullSqlItem) as d on FullSqlItem.id == d.id
	}!
	assert rows.len == 3, 'expected 3 rows, got ${rows.len}'
}

fn test_derived_join_then_where() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	// A clause after the JOIN must not be dropped by the full-SQL lowering.
	rows := sql db {
		select title from FullSqlItem join (select from FullSqlItem) as d on FullSqlItem.id == d.id where title == 'beta'
	}!
	assert rows.len == 1, 'JOIN followed by WHERE should yield 1 row, got ${rows.len}'
	assert rows[0].title == 'beta'
}

fn test_compound_predicate_preserved() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	// group by triggers full-SQL lowering; the compound WHERE must survive.
	rows := sql db {
		select title from FullSqlItem where id == 1 || id == 2 group by title
	}!
	assert rows.len == 2, 'compound WHERE should yield 2 rows, got ${rows.len}'
}

fn test_union_all_preserved() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem where id == 1 union all select title from FullSqlItem where id == 2
	}!
	assert rows.len == 2, 'UNION ALL should yield 2 rows, got ${rows.len}'
}

fn test_multi_key_order_by() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	// ids 1=alpha, 2=beta, 3=gamma; order by title desc => 3, 2, 1
	rows := sql db {
		select title, id from FullSqlItem where id in (select from FullSqlItem) order by title desc
	}!
	assert rows.len == 3
	assert rows[0].id == 3, 'multi-key ORDER BY first id should be 3, got ${rows[0].id}'
}

fn test_group_by_having_and_union_plan() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	mut plan := orm.new_sql_query_heap('FullSqlItem')
	plan.item('title')
	plan.group(orm.sql_raw('title'))
	plan.having_expr(orm.sql_predicate('id', .gt, orm.Primitive(0)))
	cfg := orm.SelectConfig{
		table: orm.Table{ name: 'FullSqlItem' }
		types: [orm.type_idx['string']]
	}
	rows := db.select_plan(cfg, plan)!
	assert rows.len == 3, 'expected 3 groups, got ${rows.len}'
}

fn test_union_plan() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	mut right := orm.new_sql_query_heap('FullSqlItem')
	right.item('title')
	mut plan := orm.new_sql_query_heap('FullSqlItem')
	plan.item('title')
	plan.union(right, false)
	cfg := orm.SelectConfig{
		table: orm.Table{ name: 'FullSqlItem' }
		types: [orm.type_idx['string']]
	}
	rows := db.select_plan(cfg, plan)!
	assert rows.len == 3, 'expected 3 distinct rows, got ${rows.len}'
}

struct FullSqlTenantRow {
	id        int @[primary; sql: serial]
	title     string
	tenant_id int
}

fn setup_full_sql_tenant_rows(mut db sqlite.DB) {
	sql db {
		create table FullSqlTenantRow
	}!
	for i, tenant in [1, 2, 3] {
		row := FullSqlTenantRow{
			title:     't${i}'
			tenant_id: tenant
		}
		sql db {
			insert row into FullSqlTenantRow
		}!
	}
}

fn test_group_by_respects_tenant_filter() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
		orm.clear_current_tenant_id()
		orm.set_tenant_filter_enabled(false)
	}
	setup_full_sql_tenant_rows(mut db)
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.set_tenant_filter_enabled(true)
	orm.set_current_tenant_id(1)
	defer {
		orm.clear_current_tenant_id()
		orm.set_tenant_filter_enabled(false)
	}
	legacy := sql db {
		select title from FullSqlTenantRow where id > 0
	}!
	assert legacy.len == 1, 'legacy tenant filter should return 1 row, got ${legacy.len}'
	grouped := sql db {
		select title from FullSqlTenantRow where id > 0 group by title
	}!
	assert grouped.len == 1, 'plan tenant filter should return 1 row, got ${grouped.len}'
	grouped_count := sql db {
		select count from FullSqlTenantRow where id > 0 group by title
	}!
	assert grouped_count == 1, 'plan tenant filter should count 1 group, got ${grouped_count}'
}

fn test_plan_through_scoped_wrapper_uses_plan_path() {
	mut raw := sqlite.connect(':memory:')!
	defer {
		raw.close() or {}
	}
	setup_full_sql_items(mut raw)
	direct := sql raw {
		select title from FullSqlItem where id == 2 group by title
	}!
	assert direct.len == 1, 'direct plan should return 1 row, got ${direct.len}'
	mut wrapped := orm.new_db(raw, orm.DataScope{ enabled: false })
	scoped := sql wrapped {
		select title from FullSqlItem where id == 2 group by title
	}!
	assert scoped.len == 1, 'scoped wrapper should use plan path and return 1 row, got ${scoped.len}'
}

fn test_group_by_binds_runtime_rhs_value() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)
	wanted := 2
	rows := sql db {
		select title from FullSqlItem where id == wanted group by title
	}!
	assert rows.len == 1, 'runtime RHS should return 1 row, got ${rows.len}'
	assert rows[0].title == 'beta'
}

fn test_group_by_with_dot_value() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table FullSqlItem
	}!
	for title in ['alpha', 'v.lang', 'gamma'] {
		mut it := FullSqlItem{ title: title }
		sql db {
			insert it into FullSqlItem
		}!
	}
	legacy := sql db {
		select title from FullSqlItem where title == 'v.lang'
	}!
	assert legacy.len == 1, 'legacy dot value should return 1 row, got ${legacy.len}'
	rows := sql db {
		select title from FullSqlItem where title == 'v.lang' group by title
	}!
	assert rows.len == 1, 'plan dot value should return 1 row, got ${rows.len}'
	assert rows[0].title == 'v.lang'
}

@[table: 'review_mapped_items']
struct ReviewMappedItem {
	id    int    @[primary; sql: serial]
	title string @[sql: 'display_title']
}

struct NoPlanDB {
mut:
	raw sqlite.DB
}

pub fn (mut db NoPlanDB) select(config orm.SelectConfig, data orm.QueryData, where orm.QueryData) ![][]orm.Primitive {
	return db.raw.select(config, data, where)
}

pub fn (mut db NoPlanDB) insert(table orm.Table, data orm.QueryData) ! {
	return db.raw.insert(table, data)
}

pub fn (mut db NoPlanDB) update(table orm.Table, data orm.QueryData, where orm.QueryData) ! {
	return db.raw.update(table, data, where)
}

pub fn (mut db NoPlanDB) delete(table orm.Table, where orm.QueryData) ! {
	return db.raw.delete(table, where)
}

pub fn (mut db NoPlanDB) create(table orm.Table, fields []orm.TableField) ! {
	return db.raw.create(table, fields)
}

pub fn (mut db NoPlanDB) drop(table orm.Table) ! {
	return db.raw.drop(table)
}

pub fn (mut db NoPlanDB) last_id() int {
	return db.raw.last_id()
}

pub fn (mut db NoPlanDB) execute(query string) ![]orm.Row {
	return db.raw.execute(query)
}

fn test_unsupported_plan_returns_error() {
	mut raw := sqlite.connect(':memory:')!
	defer {
		raw.close() or {}
	}
	setup_full_sql_items(mut raw)
	mut db := NoPlanDB{
		raw: raw
	}
	rows := sql db {
		select title from FullSqlItem where id == 2 group by title
	} or {
		assert err.msg().contains('PlanConnection'), 'expected PlanConnection error, got: ${err.msg()}'
		return
	}
	assert false, 'expected unsupported-plan error, got ${rows.len} rows'
}

fn test_group_by_resolves_mapped_identifiers() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table ReviewMappedItem
	}!
	for title in ['alpha', 'beta', 'gamma'] {
		mut it := ReviewMappedItem{ title: title }
		sql db {
			insert it into ReviewMappedItem
		}!
	}
	legacy := sql db {
		select title from ReviewMappedItem where id > 0
	}!
	assert legacy.len == 3, 'legacy mapped query should return 3 rows, got ${legacy.len}'
	rows := sql db {
		select title from ReviewMappedItem group by title
	}!
	assert rows.len == 3, 'plan mapped query should return 3 rows, got ${rows.len}'
}

struct FullSqlOther {
	id   int @[primary; sql: serial]
	name string
}

fn test_group_by_followed_by_select_keeps_statements_apart() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)
	sql db {
		create table FullSqlOther
	}!
	other := FullSqlOther{
		name: 'other'
	}
	sql db {
		insert other into FullSqlOther
	}!
	rows := sql db {
		select from FullSqlItem where id > 0 group by title
		select from FullSqlOther where id > 0
	}!
	assert rows.len == 1
	assert rows[0].name == 'other'
}

fn test_insert_followed_by_full_select() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)
	item := FullSqlItem{
		title: 'delta'
	}
	rows := sql db {
		insert item into FullSqlItem
		select from FullSqlItem where id in (select id from FullSqlItem where title == 'delta')
	}!
	assert rows.len == 1
	assert rows[0].title == 'delta'
	assert rows[0].id == 4
}

fn test_group_by_after_plain_select_in_block() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)
	rows := sql db {
		select from FullSqlItem where id == 1
		select title from FullSqlItem where id > 1 group by title order by title desc
	}!
	assert rows.len == 2
	assert rows[0].title == 'gamma'
	assert rows[1].title == 'beta'
}

fn test_set_operations_without_field_lists() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	union_rows := sql db {
		select from FullSqlItem where id == 1 union select from FullSqlItem where id == 2
	}!
	assert union_rows.len == 2, 'UNION without field lists should yield 2 rows, got ${union_rows.len}'
	assert union_rows.map(it.title).sorted() == ['alpha', 'beta']

	intersect_rows := sql db {
		select from FullSqlItem where id < 3 intersect select from FullSqlItem where id > 1
	}!
	assert intersect_rows.len == 1, 'INTERSECT should yield 1 row, got ${intersect_rows.len}'
	assert intersect_rows[0].title == 'beta'

	except_rows := sql db {
		select from FullSqlItem where id < 3 except select from FullSqlItem where id == 1
	}!
	assert except_rows.len == 1, 'EXCEPT should yield 1 row, got ${except_rows.len}'
	assert except_rows[0].id == 2
	assert except_rows[0].title == 'beta'
}

fn test_set_operation_right_side_uses_left_field_list() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	setup_full_sql_items(mut db)

	rows := sql db {
		select title from FullSqlItem where id == 1 union select from FullSqlItem where id == 3
	}!
	assert rows.len == 2, 'expected 2 rows, got ${rows.len}'
	assert rows.map(it.title).sorted() == ['alpha', 'gamma']
}
