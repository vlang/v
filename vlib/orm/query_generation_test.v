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

fn test_an_empty_array_expands_to_an_empty_placeholder_list() {
	// NOTE: `IN ()` is not valid on most engines. Measured current behaviour:
	// the guard in `gen_where_clause` only checks the *kind*, not that the array
	// has members, so an empty `[]int` still expands.
	query := wcc_delete("'", true, '?', 0, orm.QueryData{
		...wcc_ids_in
		data: [orm.Primitive([]int{})]
	})
	assert query == "DELETE FROM 'Test' WHERE 'ids' IN ();"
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
