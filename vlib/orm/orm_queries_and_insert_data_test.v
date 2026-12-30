// Coverage for the parts of `orm_select_gen` the existing `orm_fn_test.v`
// suites do not reach: `SelectConfig.joins` (every `JoinType`), the
// `AggregateKind.min`/`.max` spellings, `OrderType.asc` with a real column, and
// `select_exprs` for a raw expression and for a table-qualified field.
//
// Every expectation is a generated SQL string, so there is nothing to stub:
// the function never touches a connection.
import orm

// select_users is the smallest config that produces a column list.
const select_users = orm.SelectConfig{
	table:  orm.Table{
		name: 'user'
	}
	fields: ['id', 'name']
}

const where_name_equals = orm.QueryData{
	fields: ['name']
	kinds:  [.eq]
}

// joined adds a single JOIN to `cfg` and returns the generated statement.
fn joined(cfg orm.SelectConfig, kind orm.JoinType, right string, left_col string, right_col string, left_table string) string {
	return orm.orm_select_gen(orm.SelectConfig{
		...cfg
		joins: [
			orm.JoinConfig{
				kind:          kind
				table:         orm.Table{
					name: right
				}
				on_left_table: left_table
				on_left_col:   left_col
				on_right_col:  right_col
			},
		]
	}, "'", true, '?', 0, orm.QueryData{})
}

fn test_join_every_kind_renders_its_own_keyword() {
	// Measured: `JoinType.to_str()` decides the keyword, and the ON clause
	// always quotes the table, the left column, the right table and the right
	// column, whatever the join kind.
	assert joined(select_users, .inner, 'post', 'id', 'user_id', '') == "SELECT 'id', 'name' FROM 'user' INNER JOIN 'post' ON 'user'.'id' = 'post'.'user_id';"
	assert joined(select_users, .left, 'post', 'id', 'user_id', '') == "SELECT 'id', 'name' FROM 'user' LEFT JOIN 'post' ON 'user'.'id' = 'post'.'user_id';"
	assert joined(select_users, .right, 'post', 'id', 'user_id', '') == "SELECT 'id', 'name' FROM 'user' RIGHT JOIN 'post' ON 'user'.'id' = 'post'.'user_id';"
	assert joined(select_users, .full_outer, 'tag', 'id', 'user_id', '') == "SELECT 'id', 'name' FROM 'user' FULL OUTER JOIN 'tag' ON 'user'.'id' = 'tag'.'user_id';"
}

fn test_join_without_an_explicit_left_table_uses_the_config_table() {
	// Measured: an empty `on_left_table` falls back to `cfg.table.name`, so the
	// joined table is resolved against the table being selected from.
	assert joined(select_users, .inner, 'post', 'id', 'user_id', '') == "SELECT 'id', 'name' FROM 'user' INNER JOIN 'post' ON 'user'.'id' = 'post'.'user_id';"
}

fn test_join_with_an_explicit_left_table_uses_the_name_it_was_given() {
	assert joined(select_users, .left, 'post', 'id', 'user_id', 'account') == "SELECT 'id', 'name' FROM 'user' LEFT JOIN 'post' ON 'account'.'id' = 'post'.'user_id';"
}

fn test_join_is_emitted_between_the_from_and_the_where() {
	cfg := orm.SelectConfig{
		...select_users
		has_where: true
		has_order: true
		order:     'name'
		joins:     [
			orm.JoinConfig{
				kind:         .inner
				table:        orm.Table{
					name: 'post'
				}
				on_left_col:  'id'
				on_right_col: 'user_id'
			},
		]
	}
	query := orm.orm_select_gen(cfg, "'", true, '?', 0, where_name_equals)
	assert query == "SELECT 'id', 'name' FROM 'user' INNER JOIN 'post' ON 'user'.'id' = 'post'.'user_id' WHERE 'name' = ?0 ORDER BY 'name' ASC;"
}

fn test_two_joins_are_emitted_in_order() {
	cfg := orm.SelectConfig{
		...select_users
		joins: [
			orm.JoinConfig{
				kind:         .inner
				table:        orm.Table{
					name: 'post'
				}
				on_left_col:  'id'
				on_right_col: 'user_id'
			},
			orm.JoinConfig{
				kind:          .full_outer
				table:         orm.Table{
					name: 'tag'
				}
				on_left_table: 'post'
				on_left_col:   'id'
				on_right_col:  'post_id'
			},
		]
	}
	query := orm.orm_select_gen(cfg, "'", true, '?', 0, orm.QueryData{})
	// Measured: both joins resolve their left table against the config table
	// when `on_left_table` is empty, and against the given name when it is not.
	assert query == "SELECT 'id', 'name' FROM 'user' INNER JOIN 'post' ON 'user'.'id' = 'post'.'user_id' FULL OUTER JOIN 'tag' ON 'post'.'id' = 'tag'.'post_id';"
}

fn test_join_quote_character_is_shared_with_the_rest_of_the_query() {
	cfg := orm.SelectConfig{
		...select_users
		joins: [
			orm.JoinConfig{
				kind:         .left
				table:        orm.Table{
					name: 'post'
				}
				on_left_col:  'id'
				on_right_col: 'user_id'
			},
		]
	}
	assert orm.orm_select_gen(cfg, '`', true, '?', 0, orm.QueryData{}) == 'SELECT `id`, `name` FROM `user` LEFT JOIN `post` ON `user`.`id` = `post`.`user_id`;'
}

fn test_aggregate_kind_decides_the_projection() {
	for kind in [orm.AggregateKind.none, .count, .sum, .avg, .min, .max] {
		mut want := ''
		match kind {
			.none {
				want = "SELECT 'age' FROM 'user';"
			}
			.count {
				want = 'SELECT COUNT(*) FROM '
			}
			else {
				// The enum member name is lowercase; the emitted SQL keyword is upper.
				want = 'SELECT ${kind.str().to_upper()}('
			}
		}
		query := orm.orm_select_gen(orm.SelectConfig{
			table:           orm.Table{
				name: 'user'
			}
			aggregate_kind:  kind
			aggregate_field: 'age'
			fields:          ['age']
		}, "'", true, '?', 0, orm.QueryData{})
		if kind == .none || kind == .count {
			if kind == .none {
				assert query == want
			} else {
				assert query == want + "'user';", '${kind}: ${query}'
			}
		} else {
			assert query == want + "'age') FROM 'user';", '${kind}: ${query}'
		}
	}
}

fn test_aggregate_min_and_max_use_the_uppercase_spelling() {
	assert orm.orm_select_gen(orm.SelectConfig{
		table:           orm.Table{
			name: 'user'
		}
		aggregate_kind:  .min
		aggregate_field: 'age'
		fields:          ['age']
	}, "'", true, '?', 0, orm.QueryData{}) == "SELECT MIN('age') FROM 'user';"

	assert orm.orm_select_gen(orm.SelectConfig{
		table:           orm.Table{
			name: 'user'
		}
		aggregate_kind:  .max
		aggregate_field: 'age'
		fields:          ['age']
	}, "'", true, '?', 0, orm.QueryData{}) == "SELECT MAX('age') FROM 'user';"
}

fn test_aggregate_field_may_be_table_qualified() {
	// Measured: a `table::v_orm_table::column` aggregate field is split and both
	// halves are quoted, which keeps a column name containing a dot intact.
	query := orm.orm_select_gen(orm.SelectConfig{
		table:           orm.Table{
			name: 'user'
		}
		aggregate_kind:  .sum
		aggregate_field: 'user::v_orm_table::age'
		fields:          ['age']
	}, "'", true, '?', 0, orm.QueryData{})
	assert query == "SELECT SUM('user'.'age') FROM 'user';"
}

fn test_count_ignores_the_field_list() {
	query := orm.orm_select_gen(orm.SelectConfig{
		table:          orm.Table{
			name: 'user'
		}
		aggregate_kind: .count
		has_distinct:   true
		fields:         ['age']
	}, "'", true, '?', 0, orm.QueryData{})
	// Measured: `has_distinct` still reaches the projection, so a distinct
	// count is expressed rather than silently dropped.
	assert query == "SELECT DISTINCT COUNT(*) FROM 'user';"
}

fn test_asc_order_renders_the_asc_keyword() {
	// Measured: `orm_fn_test.v` only exercises `.desc`, with an empty `order`
	// column; the pair of a real column and the default direction is what the
	// chained callers actually generate.
	query := orm.orm_select_gen(orm.SelectConfig{
		...select_users
		has_order:  true
		order:      'name'
		order_type: .asc
	}, "'", true, '?', 0, orm.QueryData{})
	assert query == "SELECT 'id', 'name' FROM 'user' ORDER BY 'name' ASC;"
}

fn test_desc_order_renders_the_desc_keyword_for_a_named_column() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...select_users
		has_order:  true
		order:      'name'
		order_type: .desc
	}, "'", true, '?', 0, orm.QueryData{})
	assert query == "SELECT 'id', 'name' FROM 'user' ORDER BY 'name' DESC;"
}

fn test_order_column_may_be_table_qualified() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...select_users
		has_order:  true
		order:      'post::v_orm_table::created_at'
		order_type: .asc
	}, "'", true, '?', 0, orm.QueryData{})
	assert query == "SELECT 'id', 'name' FROM 'user' ORDER BY 'post'.'created_at' ASC;"
}

fn test_placeholders_without_numbering() {
	// Measured: `num: false` leaves every placeholder bare and the limit and
	// offset share one shape, which is what the drivers that bind by position
	// need.
	query := orm.orm_select_gen(orm.SelectConfig{
		...select_users
		has_where:  true
		has_limit:  true
		has_offset: true
	}, "'", false, '?', 0, where_name_equals)
	assert query == "SELECT 'id', 'name' FROM 'user' WHERE 'name' = ? LIMIT ? OFFSET ?;"
}

fn test_select_exprs_override_the_column_list() {
	cfg := orm.SelectConfig{
		table:        orm.Table{
			name: 'user'
		}
		fields:       ['id', 'age', 'note']
		select_exprs: ['id', 'user::v_orm_table::age', 'COUNT(*)']
	}
	query := orm.orm_select_gen(cfg, "'", true, '?', 0, orm.QueryData{})
	// Measured: a select expr equal to the field name is quoted as a column, a
	// table-qualified one is split and quoted, and anything else is emitted
	// verbatim so raw SQL can be projected.
	assert query == "SELECT 'id', 'user'.'age', COUNT(*) FROM 'user';"
}

fn test_select_expr_shorter_than_the_field_list_keeps_the_remaining_columns() {
	cfg := orm.SelectConfig{
		table:        orm.Table{
			name: 'user'
		}
		fields:       ['id', 'name']
		select_exprs: ['UPPER(id)']
	}
	query := orm.orm_select_gen(cfg, "'", true, '?', 0, orm.QueryData{})
	assert query == "SELECT UPPER(id), 'name' FROM 'user';"
}

// Coverage for the WHERE half of `orm_stmt_gen`: which SQL keyword each
// `OperationKind` renders, how identifiers are quoted, how the parentheses
// groups in `QueryData` are emitted, and how placeholder numbering moves.
//
// Everything here is pure string building. `orm_stmt_gen` returns the SQL and
// the (possibly filtered) insert data, so the second return value is asserted
// only where it is what the caller consumes.
//
// The `keyword` column below was read off the running library, not from the
// enum member names: `OperationKind.to_str()` (orm.v:163) maps `orm_ilike` to
// `ILIKE` and `neq` to `<>`, so neither spelling can be guessed from `kind`.

// WhereOpRow joins an operation to the keyword it emits and to whether it
// consumes one entry of `QueryData.data`. The unary kinds (`is_null`,
// `is_not_null`) are `OperationKind.is_unary`, so they render a bare column.
struct WhereOpRow {
	kind     orm.OperationKind
	keyword  string
	consumes bool
}

const wcc_op_rows = [
	WhereOpRow{orm.OperationKind.neq, '<>', true},
	WhereOpRow{orm.OperationKind.eq, '=', true},
	WhereOpRow{orm.OperationKind.gt, '>', true},
	WhereOpRow{orm.OperationKind.lt, '<', true},
	WhereOpRow{orm.OperationKind.ge, '>=', true},
	WhereOpRow{orm.OperationKind.le, '<=', true},
	WhereOpRow{orm.OperationKind.orm_like, 'LIKE', true},
	WhereOpRow{orm.OperationKind.orm_ilike, 'ILIKE', true},
	WhereOpRow{orm.OperationKind.is_null, 'IS NULL', false},
	WhereOpRow{orm.OperationKind.is_not_null, 'IS NOT NULL', false},
	WhereOpRow{orm.OperationKind.in, 'IN', true},
	WhereOpRow{orm.OperationKind.not_in, 'NOT IN', true},
]

const wcc_id_value = orm.QueryData{
	fields: ['id']
	data:   [orm.Primitive(7)]
}

const wcc_ids_in = orm.QueryData{
	fields: ['ids']
	kinds:  [.in]
}

const wcc_ab_and = orm.QueryData{
	fields: ['a', 'b']
	kinds:  [.eq, .eq]
	is_and: [true]
}

fn wcc_condition(row WhereOpRow) orm.QueryData {
	mut where := orm.QueryData{
		...wcc_id_value
		kinds: [row.kind]
	}
	if !row.consumes {
		where.data = []
	}
	return where
}

// wcc_delete builds a single-table DELETE and returns the emitted SQL.
fn wcc_delete(q string, num bool, qm string, start_pos int, where orm.QueryData) string {
	query, _ := orm.orm_stmt_gen(.default, orm.Table{
		name: 'Test'
	}, q, .delete, num, qm, start_pos, orm.QueryData{}, where)
	return query
}

fn test_every_operation_kind_renders_its_own_keyword() {
	for row in wcc_op_rows {
		where := wcc_condition(row)
		query := wcc_delete("'", false, '?', 0, where)
		expected := if row.consumes {
			"DELETE FROM 'Test' WHERE 'id' ${row.keyword} ?;"
		} else {
			"DELETE FROM 'Test' WHERE 'id' ${row.keyword};"
		}
		assert query == expected, '${row.kind}: got "${query}", want "${expected}"'
	}
}

fn test_every_operation_kind_renders_its_own_keyword_when_numbered() {
	for row in wcc_op_rows {
		where := wcc_condition(row)
		query := wcc_delete("'", true, '?', 0, where)
		expected := if row.consumes {
			"DELETE FROM 'Test' WHERE 'id' ${row.keyword} ?0;"
		} else {
			"DELETE FROM 'Test' WHERE 'id' ${row.keyword};"
		}
		assert query == expected, '${row.kind}: got "${query}", want "${expected}"'
	}
}

fn test_a_unary_kind_takes_no_placeholder_so_numbering_skips_it() {
	// A unary condition between two value conditions owns no slot, so the
	// counters run 0,1 rather than 0,1,2.
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		fields: ['a', 'gone', 'b']
		data:   [orm.Primitive(1), orm.Primitive(2)]
		kinds:  [.eq, .is_null, .eq]
		is_and: [true, true]
	})
	assert query == "DELETE FROM 'Test' WHERE 'a' = ?0 AND 'gone' IS NULL AND 'b' = ?1;"
}

fn test_the_quote_character_is_shared_by_the_table_and_every_column() {
	rows := [
		WhereQuoteRow{"'", "DELETE FROM 'Test' WHERE 'a' = ? AND 'b' = ?;"},
		WhereQuoteRow{'"', 'DELETE FROM "Test" WHERE "a" = ? AND "b" = ?;'},
		WhereQuoteRow{'`', 'DELETE FROM `Test` WHERE `a` = ? AND `b` = ?;'},
		WhereQuoteRow{'', 'DELETE FROM Test WHERE a = ? AND b = ?;'},
	]
	for row in rows {
		query := wcc_delete(row.quote, false, '?', 0, wcc_ab_and)
		assert query == row.expected, 'quote "${row.quote}": got "${query}"'
	}
}

struct WhereQuoteRow {
	quote    string
	expected string
}

fn test_one_parentheses_group_wraps_only_the_fields_it_names() {
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		fields:      ['a', 'b', 'c']
		data:        [orm.Primitive(1), orm.Primitive(2), orm.Primitive(3)]
		kinds:       [.eq, .eq, .eq]
		is_and:      [false, true]
		parentheses: [[0, 1]]
	})
	// Measured: the group is surrounded by a padding space on both sides, so
	// the opening parenthesis is separated from `WHERE` by two spaces.
	assert query == "DELETE FROM 'Test' WHERE  ( 'a' = ?0 OR 'b' = ?1 )  AND 'c' = ?2;"
}

fn test_two_parentheses_groups_keep_their_order() {
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		fields:      ['a', 'b', 'c', 'd']
		data:        [orm.Primitive(1), orm.Primitive(2), orm.Primitive(3), orm.Primitive(4)]
		kinds:       [.eq, .eq, .eq, .eq]
		is_and:      [false, false, true]
		parentheses: [[0, 1], [2, 3]]
	})
	// Measured: the closing parenthesis of the last group is emitted before the
	// statement's semicolon, so the SQL ends with " ;".
	assert query == "DELETE FROM 'Test' WHERE  ( 'a' = ?0 OR 'b' = ?1 )  OR  ( 'c' = ?2 AND 'd' = ?3 ) ;"
}

fn test_a_group_may_wrap_a_single_field() {
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		...wcc_ab_and
		data:        [orm.Primitive(1), orm.Primitive(2)]
		is_and:      [false]
		parentheses: [[0, 0], [1, 1]]
	})
	assert query == "DELETE FROM 'Test' WHERE  ( 'a' = ?0 )  OR  ( 'b' = ?1 ) ;"
}

fn test_placeholder_numbering_continues_from_start_pos() {
	query := wcc_delete('"', true, '$', 5, orm.QueryData{
		...wcc_ab_and
		data:  [orm.Primitive(1), orm.Primitive([1, 2])]
		kinds: [.eq, .in]
	})
	// Measured: an IN array advances the counter once per element, so the first
	// field after it starts at position 7 rather than 6.
	assert query == 'DELETE FROM "Test" WHERE "a" = $5 AND "b" IN ($6, $7);'
}

fn test_not_in_expands_a_typed_int_array() {
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		...wcc_ids_in
		data:  [orm.Primitive([1, 2, 3])]
		kinds: [.not_in]
	})
	assert query == "DELETE FROM 'Test' WHERE 'ids' NOT IN (?0, ?1, ?2);"
}

fn test_in_expands_a_typed_string_array() {
	query := wcc_delete("'", false, '?', 0, orm.QueryData{
		fields: ['names']
		data:   [orm.Primitive(['a', 'b'])]
		kinds:  [.in]
	})
	assert query == "DELETE FROM 'Test' WHERE 'names' IN (?, ?);"
}

fn test_in_expands_an_array_of_primitives() {
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		...wcc_ids_in
		data: [orm.Primitive([orm.Primitive(4), orm.Primitive(5)])]
	})
	assert query == "DELETE FROM 'Test' WHERE 'ids' IN (?0, ?1);"
}

fn test_an_empty_in_array_matches_no_rows() {
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		...wcc_ids_in
		data: [orm.Primitive([]int{})]
	})
	assert query == "DELETE FROM 'Test' WHERE 1 = 0;"
}

fn test_an_empty_not_in_array_matches_every_row() {
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		...wcc_ids_in
		kinds: [.not_in]
		data:  [orm.Primitive([]int{})]
	})
	assert query == "DELETE FROM 'Test' WHERE 1 = 1;"
}

fn test_in_with_a_scalar_value_emits_a_bare_placeholder() {
	// NOTE: only an array-shaped value gets a parenthesised list. A scalar bound
	// to `.in` renders `IN ?` with no parentheses, which is invalid SQL on every
	// named engine. The DataScope path guards this with
	// `filter_value_matches_operator` (orm_scope.v:187); `gen_where_clause` does
	// not, so the guard is the caller's job.
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		...wcc_id_value
		kinds: [.in]
	})
	assert query == "DELETE FROM 'Test' WHERE 'id' IN ?0;"
}

fn test_a_delete_without_where_fields_still_emits_the_keyword() {
	// NOTE: `DELETE FROM 'Test' WHERE ;` is emitted rather than omitting the
	// keyword. No caller in this module reaches it, because the `sql` block
	// omits a WHERE-less delete, but the string builder does not check.
	query := wcc_delete("'", true, '?', 0, orm.QueryData{})
	assert query == "DELETE FROM 'Test' WHERE ;"
}

fn test_adjacent_conditions_join_with_and_or_or() {
	and_query := wcc_delete("'", false, '?', 0, wcc_ab_and)
	assert and_query == "DELETE FROM 'Test' WHERE 'a' = ? AND 'b' = ?;"

	or_query := wcc_delete("'", false, '?', 0, orm.QueryData{
		...wcc_ab_and
		is_and: [false]
	})
	assert or_query == "DELETE FROM 'Test' WHERE 'a' = ? OR 'b' = ?;"
}

fn test_update_shares_the_placeholder_counter_with_its_set_clause() {
	// The SET clause consumes one placeholder per field before the WHERE starts,
	// so numbering must not restart at `start_pos`.
	query, _ := orm.orm_stmt_gen(.default, orm.Table{
		name: 'Test'
	}, "'", .update, true, '?', 0, orm.QueryData{
		fields: ['a', 'b']
	}, orm.QueryData{
		fields: ['c', 'd']
		kinds:  [.eq, .eq]
		is_and: [true]
	})
	assert query == "UPDATE 'Test' SET 'a' = ?0, 'b' = ?1 WHERE 'c' = ?2 AND 'd' = ?3;"
}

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

// Coverage for the `orm` helpers that turn upsert data into SQL, and for the
// two error factories the SQL upsert path reports. The upsert tests use only
// strings and structs.
//
// Expected values were read off the running library. `prepare_upsert` is
// asserted through the shape it produces for `QueryData`, because that is the
// contract the callers consume: which fields survive into the INSERT, and which
// conflict predicate the UPDATE uses.

// upsert_table is a plain `Table` with no attributes, the shape `upsert()` is
// called with for a struct that has no `@[unique_key]`.
fn upsert_table() orm.Table {
	return orm.new_table('users', [])
}

// upsert_row builds a single-row INSERT's worth of `QueryData`.
fn upsert_row(fields []string, values []orm.Primitive) orm.QueryData {
	return orm.QueryData{
		fields: fields
		data:   values
	}
}

fn test_new_table_keeps_its_name_and_attributes() {
	attrs := [
		VAttribute{
			name: 'comment'
			arg:  'accounts of the system'
			kind: .string
		},
	]
	table := orm.new_table('users', attrs)
	assert table.name == 'users'
	assert table.attrs.len == 1
	assert table.attrs[0].name == 'comment'
	assert table.attrs[0].arg == 'accounts of the system'
}

fn test_new_table_starts_with_no_fields_or_columns() {
	table := upsert_table()
	// Measured: `fields` and `columns` are filled by the caller as it walks the
	// struct, so the constructor leaves both empty rather than guessing.
	assert table.fields.len == 0
	assert table.columns.len == 0
}

fn test_prepare_upsert_builds_an_equality_where_for_one_conflict_group() {
	up := orm.prepare_upsert(upsert_row(['name', 'age'], [orm.Primitive('alice'), orm.Primitive(30)]), [['name']])
	assert up.valid
	assert up.insert_data.fields == ['name', 'age']
	assert up.where.fields == ['name']
	assert up.where.kinds == [.eq]
	assert up.where.data == [orm.Primitive('alice')]
	assert up.where.is_and.len == 0
	assert up.where.parentheses.len == 0
}

fn test_prepare_upsert_joins_two_conflict_groups_with_or() {
	up := orm.prepare_upsert(upsert_row(['name', 'age', 'city'], [
		orm.Primitive('alice'),
		orm.Primitive(30),
		orm.Primitive('rome'),
	]), [['name'], ['city']])
	assert up.valid
	assert up.where.fields == ['name', 'city']
	assert up.where.kinds == [.eq, .eq]
	assert up.where.data == [orm.Primitive('alice'), orm.Primitive('rome')]
	// Measured: a second group is OR'ed against the first, not AND'ed.
	assert up.where.is_and == [false]
	assert up.where.parentheses.len == 0
}

fn test_prepare_upsert_parenthesises_a_composite_conflict_group() {
	up := orm.prepare_upsert(upsert_row(['scope', 'key'], [orm.Primitive('web'),
		orm.Primitive('theme')]), [['scope', 'key']])
	assert up.valid
	assert up.where.fields == ['scope', 'key']
	assert up.where.data == [orm.Primitive('web'), orm.Primitive('theme')]
	// Measured: the members of one group are AND'ed and the whole group is
	// wrapped, so `scope = ? AND key = ?` cannot leak across an OR.
	assert up.where.is_and == [true]
	assert up.where.parentheses == [[0, 1]]
}

fn test_prepare_upsert_is_invalid_without_a_usable_conflict_group() {
	up := orm.prepare_upsert(upsert_row(['name'], [orm.Primitive('alice')]), [])
	assert !up.valid
	assert up.insert_data.fields == ['name']
	assert up.where.fields.len == 0
}

fn test_prepare_upsert_skips_conflict_groups_absent_from_the_data() {
	up := orm.prepare_upsert(upsert_row(['name'], [orm.Primitive('alice')]), [
		['email'],
		['name'],
	])
	// Measured: the unusable group is dropped and the surviving one still gives
	// a usable conflict predicate, so the upsert stays valid.
	assert up.valid
	assert up.where.fields == ['name']
	assert up.where.data == [orm.Primitive('alice')]
}

fn test_prepare_upsert_is_invalid_when_a_conflict_field_has_no_value() {
	up := orm.prepare_upsert(orm.QueryData{
		fields: ['name', 'age']
		data:   [orm.Primitive('alice')]
	}, [['age']])
	// Measured: the field name is present but row 0 has no value for it, so
	// `build_upsert_where` errors out and the result is reported unusable
	// rather than panicking.
	assert !up.valid
	assert up.insert_data.fields == ['name', 'age']
	assert up.where.fields.len == 0
}

fn test_prepare_upsert_ignores_an_empty_conflict_group() {
	up := orm.prepare_upsert(upsert_row(['name'], [orm.Primitive('alice')]), [[]])
	assert !up.valid
	assert up.where.fields.len == 0
}

fn test_prepare_upsert_drops_auto_fields_from_the_insert_data() {
	up := orm.prepare_upsert(orm.QueryData{
		fields:      ['id', 'name']
		data:        [orm.Primitive(0), orm.Primitive('alice')]
		auto_fields: [0]
	}, [['name']])
	// Measured: the `id` placeholder is left out so the database assigns it,
	// and the column indexes the conflict group refers to are the *prepared*
	// ones, not the caller's.
	assert up.valid
	assert up.insert_data.fields == ['name']
	assert up.insert_data.data == [orm.Primitive('alice')]
	assert up.where.fields == ['name']
	assert up.where.data == [orm.Primitive('alice')]
}

fn test_prepare_upsert_uses_the_first_row_of_a_bulk_insert() {
	up := orm.prepare_upsert(orm.QueryData{
		fields:     ['name', 'age']
		data:       [orm.Primitive('a'), orm.Primitive(1), orm.Primitive('b'), orm.Primitive(2)]
		batch_rows: 2
	}, [['name']])
	assert up.valid
	assert up.insert_data.batch_rows == 2
	assert up.insert_data.data.len == 4
	assert up.where.fields == ['name']
	assert up.where.data == [orm.Primitive('a')]
}

fn test_prepare_upsert_keeps_a_null_conflict_value() {
	up := orm.prepare_upsert(upsert_row(['name', 'note'], [orm.Primitive('alice'),
		orm.Primitive(orm.Null{})]), [['note']])
	assert up.valid
	assert up.where.fields == ['note']
	assert up.where.data.len == 1
	assert up.where.data[0] is orm.Null
}

fn test_upsert_count_reads_the_first_cell_of_the_first_row() {
	assert orm.upsert_count([[orm.Primitive(1)]]) == 1
	// Measured: the count arrives as whichever integer width the driver chose,
	// and all three spellings are converted.
	assert orm.upsert_count([[orm.Primitive(i64(7))]]) == 7
	assert orm.upsert_count([[orm.Primitive(u64(9))]]) == 9
}

fn test_upsert_count_reads_the_first_cell_not_the_first_row() {
	rows := [[orm.Primitive(3), orm.Primitive(4)], [orm.Primitive(5)]]
	assert orm.upsert_count(rows) == 3
}

fn test_upsert_count_is_zero_without_a_usable_cell() {
	assert orm.upsert_count([]) == 0
	assert orm.upsert_count([[]]) == 0
}

fn test_upsert_count_is_zero_for_a_non_integer_cell() {
	// Measured: a string, a float, a bool or a null all fall through to 0
	// rather than raising, because a driver returning one is a driver bug and
	// this is called on the cold path of an error.
	assert orm.upsert_count([[orm.Primitive('12')]]) == 0
	assert orm.upsert_count([[orm.Primitive(f64(12.0))]]) == 0
	assert orm.upsert_count([[orm.Primitive(true)]]) == 0
	assert orm.upsert_count([[orm.Primitive(orm.Null{})]]) == 0
}

fn test_upsert_missing_conflict_error_names_the_table() {
	if _ := orm.upsert_missing_conflict_error(upsert_table()) {
		assert false, 'upsert_missing_conflict_error must always fail'
	} else {
		assert err.msg() == 'upsert(): table `users` needs at least one primary or unique field with a concrete value'
	}
}

fn test_upsert_ambiguous_error_names_the_table() {
	if _ := orm.upsert_ambiguous_error(orm.new_table('accounts', [])) {
		assert false, 'upsert_ambiguous_error must always fail'
	} else {
		assert err.msg() == 'upsert(): upsert on table `accounts` matched multiple rows'
	}
}

// ConsumingIdDb mimics a pooled `db.pg.DB`, where `last_id()` hands out the id
// stashed by the previous insert once and returns 0 afterwards.
struct ConsumingIdDb {
mut:
	next_id    int
	stashed_id int
	reads      int
	parent_ids []orm.Primitive
}

struct Item {
	id   int @[primary; sql: serial]
	name string
}

fn (mut db ConsumingIdDb) select(_ orm.SelectConfig, _ orm.QueryData, _ orm.QueryData) ![][]orm.Primitive {
	return [][]orm.Primitive{}
}

fn (mut db ConsumingIdDb) insert(_ orm.Table, data orm.QueryData) ! {
	if 'parent_id' in data.fields {
		db.parent_ids << data.data[data.fields.index('parent_id')]
	}
	db.next_id++
	db.stashed_id = db.next_id
}

fn (mut db ConsumingIdDb) update(_ orm.Table, _ orm.QueryData, _ orm.QueryData) ! {}

fn (mut db ConsumingIdDb) delete(_ orm.Table, _ orm.QueryData) ! {}

fn (mut db ConsumingIdDb) create(_ orm.Table, _ []orm.TableField) ! {}

fn (mut db ConsumingIdDb) drop(_ orm.Table) ! {}

fn (mut db ConsumingIdDb) last_id() int {
	db.reads++
	id := db.stashed_id
	db.stashed_id = 0
	return id
}

fn (mut db ConsumingIdDb) execute(_ string) ![]orm.Row {
	return []orm.Row{}
}

fn test_insert_reads_last_id_once_per_row() {
	mut db := ConsumingIdDb{}
	item := Item{
		name: 'a'
	}
	first_id := sql db {
		insert item into Item
	}!
	second_id := sql db {
		insert item into Item
	}!
	assert first_id == 1
	assert second_id == 2
	assert db.reads == 2

	items := [item, item]
	last_id := sql db {
		insert items into Item
	}!
	assert last_id == 4
	assert db.reads == 4
}

struct SerialKeyParent {
	key      int @[primary; serial; sql: 'record_id']
	name     string
	children []SerialKeyChild @[fkey: 'parent_id']
}

struct SerialKeyChild {
	id        int @[primary; sql: serial]
	parent_id int
}

fn test_insert_uses_supplied_or_generated_serial_parent_key() ! {
	mut db := ConsumingIdDb{}
	explicit := SerialKeyParent{ key: 42, name: 'explicit', children: [SerialKeyChild{}] }
	explicit_id := sql db {
		insert explicit into SerialKeyParent
	}!
	assert db.parent_ids == [orm.Primitive(42)]
	assert explicit_id == 42

	// The first parent and child consumed IDs 1 and 2 from the fake driver.
	generated := SerialKeyParent{ key: 0, name: 'generated', children: [SerialKeyChild{}] }
	generated_id := sql db {
		insert generated into SerialKeyParent
	}!
	assert db.parent_ids == [orm.Primitive(42), orm.Primitive(3)]
	assert generated_id == 3
	assert db.reads == 4
}

// Coverage for the *global* tenant filter state machine: the enable/disable
// flag, field-name normalisation, the current-tenant slot, and the
// snapshot/restore that `with_tenant`/`without_tenant_filter` rely on.
//
// Every entry point here mutates one process-global, so each test resets it in
// a `defer` the way `orm_fn_test.v` does. The reset cannot be shared with that
// file: a directory-level `v test vlib/orm/` compiles the test files together.
//
// Note the whole surface is `@[deprecated]`. That is asserted nowhere here; the
// deprecation is a property of the annotation, not of the behaviour.

// tfs_default leaves the global state as the rest of the module expects it:
// enabled, the default field name, and no current tenant.
fn tfs_default() {
	orm.set_tenant_filter_enabled(true)
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.clear_current_tenant_id()
}

fn tfs_table() orm.Table {
	return orm.new_table('test_table', [])
}

fn tfs_apply(where orm.QueryData) orm.QueryData {
	return orm.apply_tenant_filter(tfs_table(), where)
}

fn test_set_tenant_filter_enabled_false_stops_the_filter_being_applied() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(21)

	orm.set_tenant_filter_enabled(false)
	// Measured: the input is returned untouched, so the caller's own WHERE is
	// still intact and no tenant condition is added.
	filtered := tfs_apply(orm.QueryData{
		fields: ['id']
		data:   [orm.Primitive(1)]
		kinds:  [.eq]
	})
	assert filtered.fields == ['id']
	assert filtered.data == [orm.Primitive(1)]
}

fn test_configure_tenant_filter_can_disable_the_filter_outright() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(21)

	orm.configure_tenant_filter(enabled: false, field_name: 'tenant_id')
	assert tfs_apply(orm.QueryData{}).fields.len == 0
}

fn test_set_tenant_filter_enabled_true_re_enables_it() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(21)
	orm.set_tenant_filter_enabled(false)
	orm.set_tenant_filter_enabled(true)

	assert tfs_apply(orm.QueryData{}).fields == ['tenant_id']
}

fn test_an_empty_field_name_falls_back_to_the_default() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(21)

	orm.configure_tenant_filter(field_name: '')
	// Measured: an empty name is not an error, it becomes `tenant_id`.
	assert tfs_apply(orm.QueryData{}).fields == ['tenant_id']
}

fn test_a_field_name_is_trimmed_of_whitespace_and_quotes() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(21)

	// Measured: `trim_attr_arg` strips the surrounding whitespace first and then
	// one matching pair of quotes, so the SQL column name is bare.
	orm.configure_tenant_filter(field_name: "  'acme_id' ")
	assert tfs_apply(orm.QueryData{}).fields == ['acme_id']

	// Measured: whitespace *inside* the quotes never reaches the SQL. The name
	// is normalised twice — once when `configure_tenant_filter` stores it and
	// again in `apply_tenant_filter` — and the second `trim_space` removes it
	// either way, so the emitted column is bare.
	orm.configure_tenant_filter(field_name: "'  acme_id  '")
	assert tfs_apply(orm.QueryData{}).fields == ['acme_id']

	orm.configure_tenant_filter(field_name: '   ')
	assert tfs_apply(orm.QueryData{}).fields == ['tenant_id']
}

fn test_setting_the_tenant_to_null_clears_it() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(21)
	assert tfs_apply(orm.QueryData{}).fields == ['tenant_id']

	orm.set_current_tenant_id(orm.Null{})
	// Measured: a Null tenant is treated as "no tenant", not as a NULL
	// comparison, so no condition is appended at all.
	assert tfs_apply(orm.QueryData{}).fields.len == 0
}

fn test_a_string_tenant_records_a_string_type_index() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id('acme')

	filtered := tfs_apply(orm.QueryData{})
	assert filtered.data == [orm.Primitive('acme')]
	// Measured: the reported type index comes from the same `type_string`
	// constant the DDL generator uses for a string column.
	assert filtered.types == [orm.type_string]
}

fn test_with_tenant_restores_a_disabled_previous_state() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(9)
	// Deliberately start *disabled*: the snapshot has to restore the flag, not
	// just force it back on.
	orm.set_tenant_filter_enabled(false)

	inside := orm.with_tenant_value[orm.QueryData](33, fn () orm.QueryData {
		return tfs_apply(orm.QueryData{})
	})
	assert inside.fields == ['tenant_id']
	assert inside.data == [orm.Primitive(33)]

	after := tfs_apply(orm.QueryData{})
	assert after.fields.len == 0
}

fn test_without_tenant_filter_value_restores_the_previous_tenant() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(9)

	off := orm.without_tenant_filter_value[orm.QueryData](fn () orm.QueryData {
		return tfs_apply(orm.QueryData{})
	})
	assert off.fields.len == 0

	on := tfs_apply(orm.QueryData{})
	assert on.fields == ['tenant_id']
	assert on.data == [orm.Primitive(9)]
}

fn test_with_tenant_value_restores_after_a_failing_callback() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(9)

	orm.with_tenant[orm.QueryData](33, fn () !orm.QueryData {
		return error('boom')
	}) or {}

	after := tfs_apply(orm.QueryData{})
	assert after.fields == ['tenant_id']
	assert after.data == [orm.Primitive(9)]
}

fn test_a_tenant_field_attribute_overrides_the_global_name() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(5)

	// Measured: the attribute argument goes through the same trimming path, so
	// quotes are accepted here too.
	with_override := orm.apply_tenant_filter(orm.new_table('test_table', [
		VAttribute{
			name:    'tenant_field'
			has_arg: true
			arg:     " 'company_id' "
			kind:    .string
		},
	]), orm.QueryData{})
	assert with_override.fields == ['company_id']

	// An empty override argument is ignored rather than clearing the name.
	with_empty_override := orm.apply_tenant_filter(orm.new_table('test_table', [
		VAttribute{
			name:    'tenant_field'
			has_arg: true
			arg:     '   '
			kind:    .string
		},
	]), orm.QueryData{})
	assert with_empty_override.fields == ['tenant_id']
}

fn test_a_filtered_table_is_returned_as_is() {
	defer {
		tfs_default()
	}
	tfs_default()
	orm.set_current_tenant_id(5)

	ignored := orm.apply_tenant_filter(orm.new_table('test_table', [
		VAttribute{
			name: 'ignore_tenant_filter'
		},
	]), orm.QueryData{})
	assert ignored.fields.len == 0
	assert ignored.data.len == 0
}

// Coverage for the uninitialised half of `transaction.v`. `Tx.inner` and
// `Savepoint.inner` are `&TxInner`/`&SavepointInner` fields whose default is a
// nil pointer, so a zero value is constructible from outside the module and
// `ensure_active` has an explicit branch for it.
//
// Nothing here opens a connection: `ensure_active` and `last_id` both return
// or read from the handle before any driver is touched, so the nil path is
// reachable with no database at all.

fn test_a_zero_transaction_handle_reports_it_is_not_initialized() {
	mut tx := orm.Tx{}

	// Measured: `ensure_active` checks `isnil(tx.inner)` first, so a nil handle
	// is a distinct error from an inactive one rather than a panic.
	tx.commit() or { assert err.msg() == 'transaction is not initialized' }
	tx.rollback() or { assert err.msg() == 'transaction is not initialized' }
	tx.savepoint() or { assert err.msg() == 'transaction is not initialized' }
}

fn test_the_crud_methods_refuse_a_zero_transaction_handle() {
	mut tx := orm.Tx{}
	table := orm.new_table('users', [])
	empty := orm.QueryData{}

	tx.select(orm.SelectConfig{}, empty, empty) or {
		assert err.msg() == 'transaction is not initialized'
	}
	tx.insert(table, empty) or {
		assert err.msg() == 'transaction is not initialized'
	}
	tx.update(table, empty, empty) or {
		assert err.msg() == 'transaction is not initialized'
	}
	tx.delete(table, empty) or {
		assert err.msg() == 'transaction is not initialized'
	}
	tx.create(table, [orm.TableField{}]) or {
		assert err.msg() == 'transaction is not initialized'
	}
	tx.drop(table) or {
		assert err.msg() == 'transaction is not initialized'
	}
	tx.execute('SELECT 1') or {
		assert err.msg() == 'transaction is not initialized'
	}
}

fn test_a_nested_transaction_refuses_a_zero_transaction_handle() {
	mut tx := orm.Tx{}

	tx.transaction[int](fn (mut inner orm.Tx) !int {
		return 1
	}) or {
		assert err.msg() == 'transaction is not initialized'
	}
}

fn test_last_id_of_a_zero_transaction_handle_is_zero() {
	// Measured: `last_id` guards with `isnil` and returns 0 instead of
	// dereferencing the handle, so it is the one method that cannot fail.
	mut tx := orm.Tx{}
	assert tx.last_id() == 0
}

fn test_a_zero_savepoint_reports_it_is_not_initialized() {
	mut sp := orm.Savepoint{}

	sp.rollback() or { assert err.msg() == 'savepoint is not initialized' }
	sp.release() or { assert err.msg() == 'savepoint is not initialized' }
}
