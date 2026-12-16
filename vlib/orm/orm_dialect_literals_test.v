import orm

// A backtick delimited `default:` value is rendered as a quoted SQL literal.
// Single quotes are doubled on every dialect. A backslash has no single MySQL
// spelling - its meaning depends on the server's NO_BACKSLASH_ESCAPES sql_mode,
// which orm_table_gen() cannot know - so it is rejected there instead of being
// stored as one or two backslashes depending on the mode.
// See https://github.com/vlang/v/issues/27987
fn dialect_fields(default_arg string) []orm.TableField {
	return [
		orm.TableField{
			name:     'val'
			typ:      typeof[string]().idx
			nullable: true
			attrs:    [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     default_arg
					kind:    .string
				},
			]
		},
	]
}

fn dialect_sql_type_from_v(typ int) !string {
	return if typ == orm.type_idx['int'] { 'INT' } else { 'TEXT' }
}

fn gen(dialect orm.SQLDialect, default_arg string) !string {
	table := orm.Table{
		name: 'test_table'
	}
	fields := dialect_fields(default_arg)
	return orm.orm_table_gen(dialect, table, '`', true, 0, fields, dialect_sql_type_from_v, false)
}

fn test_quotes_are_doubled_on_every_dialect() {
	for dialect in [orm.SQLDialect.default, .mysql, .pg, .sqlite, .h2] {
		query := gen(dialect, r"`o'brien`")!
		assert query.contains("DEFAULT 'o''brien'"), '${dialect}: ${query}'
	}
}

fn test_backslashes_are_kept_verbatim_on_standard_dialects() {
	for dialect in [orm.SQLDialect.default, .pg, .sqlite, .h2] {
		query := gen(dialect, r'`C:\tmp\new`')!
		assert query.contains(r"DEFAULT 'C:\tmp\new'"), '${dialect}: ${query}'
	}
}

fn test_backslash_in_a_mysql_literal_default_is_rejected() {
	gen(.mysql, r'`C:\tmp\new`') or {
		assert err.msg().contains('backslash')
		assert err.msg().contains('NO_BACKSLASH_ESCAPES')
		return
	}
	assert false, 'a backslash in a MySQL literal default should be rejected'
}

// The `sql db { create table T }` statement is lowered into orm.v_sql_create_table[T],
// which rebuilds every field's attributes from the comptime `field.attrs` strings
// (orm_field_attrs_from_strings). That is the path the Function Call API and the V3
// backend take, and it is distinct from the orm_table_gen() unit test in
// orm_fn_test.v. This driver is pure V, so both backends compile it as is.
// See https://github.com/vlang/v/issues/27987
struct FakeDB {
mut:
	last string
}

fn (mut db FakeDB) select(_config orm.SelectConfig, _data orm.QueryData, _where orm.QueryData) ![][]orm.Primitive {
	return [][]orm.Primitive{}
}

fn (mut db FakeDB) insert(_table orm.Table, _data orm.QueryData) ! {}

fn (mut db FakeDB) update(_table orm.Table, _data orm.QueryData, _where orm.QueryData) ! {}

fn (mut db FakeDB) delete(_table orm.Table, _where orm.QueryData) ! {}

fn (mut db FakeDB) create(table orm.Table, fields []orm.TableField) ! {
	db.last = orm.orm_table_gen(.default, table, '`', true, 0, fields, fake_sql_type_from_v, false)!
}

fn (mut db FakeDB) drop(_table orm.Table) ! {}

fn (mut db FakeDB) last_id() int {
	return 0
}

fn (mut db FakeDB) execute(_query string) ![]orm.Row {
	return []orm.Row{}
}

fn fake_sql_type_from_v(typ int) !string {
	return if typ == orm.type_idx['int'] { 'INT' } else { 'TEXT' }
}

@[table: 'demo_default']
struct DemoDefault {
	home_path string @[default: '`/dashboard`']
	tags      string @[default: '`["all"]`']
	method    string @[default: '`POST`']
	quoted    string @[default: "`o'brien`"]
	empty     string @[default: '``']
	amount    int    @[default: 42]
	created   string @[default: 'CURRENT_TIMESTAMP']
}

fn test_backtick_defaults_survive_the_comptime_attribute_path() {
	mut db := FakeDB{}
	sql db {
		create table DemoDefault
	}!
	assert db.last == 'CREATE TABLE IF NOT EXISTS `demo_default` (`home_path` TEXT DEFAULT ' + "'/dashboard'" + ' NOT NULL, `tags` TEXT DEFAULT ' + '\'["all"]\'' + ' NOT NULL, `method` TEXT DEFAULT ' + "'POST'" + ' NOT NULL, `quoted` TEXT DEFAULT ' + "'o''brien'" + ' NOT NULL, `empty` TEXT DEFAULT ' + "''" + ' NOT NULL, `amount` INT DEFAULT 42 NOT NULL, `created` TEXT DEFAULT CURRENT_TIMESTAMP NOT NULL);'
}

fn mssql_type_from_v(typ int) !string {
	return if typ == orm.type_idx['int'] { 'INT' } else { 'NVARCHAR(255)' }
}

fn test_mssql_empty_insert_uses_default_values() {
	query, _ := orm.orm_stmt_gen(.mssql, orm.Table{ name: 'users' }, '"', .insert, false, '?', 1,
		orm.QueryData{}, orm.QueryData{})
	assert query == 'INSERT INTO "users" DEFAULT VALUES;', query
}

fn test_mssql_select_limit_only_adds_order_by() {
	cfg := orm.SelectConfig{
		table:     orm.Table{ name: 'users' }
		fields:    ['id']
		types:     [orm.type_idx['int']]
		has_limit: true
	}
	query := orm.orm_select_gen_with_dialect(.mssql, cfg, '"', false, '?', 1, orm.QueryData{})
	assert query == 'SELECT "id" FROM "users" ORDER BY (SELECT NULL) OFFSET 0 ROWS FETCH NEXT ? ROWS ONLY;', query
}

fn test_mssql_distinct_pagination_orders_by_a_selected_column() {
	cfg := orm.SelectConfig{
		table:        orm.Table{ name: 'users' }
		fields:       ['id']
		types:        [orm.type_idx['int']]
		has_distinct: true
		has_limit:    true
		has_offset:   true
	}
	query := orm.orm_select_gen_with_dialect(.mssql, cfg, '"', false, '?', 1, orm.QueryData{})
	assert query == 'SELECT DISTINCT "id" FROM "users" ORDER BY 1 OFFSET ? ROWS FETCH NEXT ? ROWS ONLY;', query
}

fn test_mssql_select_keeps_existing_order_by() {
	cfg := orm.SelectConfig{
		table:      orm.Table{ name: 'users' }
		fields:     ['id']
		types:      [orm.type_idx['int']]
		has_order:  true
		order:      'id'
		order_type: .asc
		has_limit:  true
	}
	query := orm.orm_select_gen_with_dialect(.mssql, cfg, '"', false, '?', 1, orm.QueryData{})
	assert query == 'SELECT "id" FROM "users" ORDER BY "id" ASC OFFSET 0 ROWS FETCH NEXT ? ROWS ONLY;', query
}

fn test_mssql_select_offset_precedes_fetch_with_numbered_markers() {
	cfg := orm.SelectConfig{
		table:      orm.Table{ name: 'users' }
		fields:     ['id']
		types:      [orm.type_idx['int']]
		has_limit:  true
		has_offset: true
	}
	query := orm.orm_select_gen_with_dialect(.mssql, cfg, '"', true, '@p', 1, orm.QueryData{})
	assert query.ends_with('OFFSET @p2 ROWS FETCH NEXT @p1 ROWS ONLY;'), query
}

fn test_mssql_table_gen_uses_string_literal_for_xtype() {
	fields := [
		orm.TableField{
			name: 'id'
			typ:  orm.type_idx['int']
		},
	]
	query := orm.orm_table_gen(.mssql, orm.Table{ name: 'users' }, '"', true, 0, fields,
		mssql_type_from_v, true)!
	assert query.starts_with('IF NOT EXISTS (SELECT * FROM sysobjects WHERE name=\'users\' and xtype=\'U\') CREATE TABLE "users" ('), query
}

fn test_mssql_table_gen_escapes_name_in_existence_guard() {
	fields := [
		orm.TableField{
			name: 'id'
			typ:  orm.type_idx['int']
		},
	]
	query := orm.orm_table_gen(.mssql, orm.Table{ name: "users'o" }, '"', true, 0, fields,
		mssql_type_from_v, true)!
	assert query.starts_with('IF NOT EXISTS (SELECT * FROM sysobjects WHERE name=\'users\'\'o\' and xtype=\'U\') CREATE TABLE "users\'o" ('), query
}
