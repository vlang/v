module orm

// These tests exercise the SQL text generators directly, without a database
// connection, so they also run on hosts where no sqlite driver is available.

fn sqlgen_test_sql_from_v(typ int) !string {
	if typ == type_idx['int'] {
		return 'INTEGER'
	}
	if typ == type_string {
		return 'TEXT'
	}
	if typ == serial {
		return 'SERIAL'
	}
	return error('unsupported type ${typ}')
}

fn sqlgen_test_table() Table {
	return new_table('users', [])
}

fn test_orm_stmt_gen_insert_uses_numbered_placeholders() {
	table := sqlgen_test_table()
	data := QueryData{
		fields: ['id', 'name']
		data:   [Primitive(1), Primitive('sam')]
	}
	sql, returned := orm_stmt_gen(.sqlite, table, '"', .insert, true, '$', 1, data,
		QueryData{})
	assert sql == 'INSERT INTO "users" ("id", "name") VALUES ($1, $2);'
	assert returned.fields == ['id', 'name']
	assert returned.data.len == 2
}

fn test_orm_stmt_gen_insert_without_values_per_dialect() {
	table := sqlgen_test_table()
	dialects := [SQLDialect.sqlite, SQLDialect.pg, SQLDialect.h2, SQLDialect.mssql]
	for dialect in dialects {
		sql, _ := orm_stmt_gen(dialect, table, '"', .insert, false, '?', 1, QueryData{},
			QueryData{})
		assert sql == 'INSERT INTO "users" DEFAULT VALUES;', '${dialect}: ${sql}'
	}
	sql, _ := orm_stmt_gen(.mysql, table, '"', .insert, false, '?', 1, QueryData{}, QueryData{})
	assert sql == 'INSERT INTO "users" () VALUES ();', sql
}

fn test_orm_stmt_gen_batch_insert_repeats_value_rows() {
	table := sqlgen_test_table()
	data := QueryData{
		fields:     ['name']
		data:       [Primitive('a'), Primitive('b')]
		batch_rows: 2
	}
	sql, _ := orm_stmt_gen(.sqlite, table, '"', .insert, true, '?', 1, data, QueryData{})
	assert sql == 'INSERT INTO "users" ("name") VALUES (?1), (?2);', sql
}

fn test_orm_stmt_gen_batch_insert_drops_all_zero_auto_field() {
	table := sqlgen_test_table()
	data := QueryData{
		fields:      ['id', 'name']
		data:        [Primitive(Null{}), Primitive('a')]
		auto_fields: [0]
		batch_rows:  1
	}
	sql, returned := orm_stmt_gen(.sqlite, table, '"', .insert, false, '?', 1, data,
		QueryData{})
	assert sql == 'INSERT INTO "users" ("name") VALUES (?);', sql
	assert returned.fields == ['name']
	assert returned.auto_fields.len == 0
}

fn test_orm_stmt_gen_batch_insert_keeps_auto_field_with_one_value() {
	table := sqlgen_test_table()
	data := QueryData{
		fields:      ['id', 'name']
		data:        [Primitive(Null{}), Primitive('a'), Primitive(7), Primitive('b')]
		auto_fields: [0]
		batch_rows:  2
	}
	sql, returned := orm_stmt_gen(.sqlite, table, '"', .insert, false, '?', 1, data,
		QueryData{})
	assert sql == 'INSERT INTO "users" ("id", "name") VALUES (?, ?), (?, ?);', sql
	assert returned.fields == ['id', 'name']
	assert returned.data.len == 4
}

fn test_orm_stmt_gen_update_with_infix_value() {
	table := sqlgen_test_table()
	leaf := Primitive(2)
	data := QueryData{
		fields: ['age']
		data:   [Primitive(InfixType{
			name:     'count'
			operator: .add
			right:    &leaf
		})]
	}
	where := QueryData{
		fields: ['id']
		data:   [Primitive(3)]
		kinds:  [.eq]
	}
	sql, returned := orm_stmt_gen(.sqlite, table, '"', .update, true, '$', 1, data, where)
	assert sql == 'UPDATE "users" SET "age" = count + $1 WHERE "id" = $2;', sql
	assert returned.fields == ['age']

	vsql_sql, _ := orm_stmt_gen(.vsql, table, '"', .update, false, '?', 1, data, where)
	assert vsql_sql == 'UPDATE "users" SET "age" = "count" + ? WHERE "id" = ?;', vsql_sql
}

fn test_orm_stmt_gen_batch_update_uses_case_expression() {
	table := sqlgen_test_table()
	data := QueryData{
		fields:     ['name']
		data:       [Primitive('a'), Primitive('b')]
		batch_rows: 2
		batch_key:  'id'
	}
	sql, _ := orm_stmt_gen(.sqlite, table, '"', .update, true, '$', 1, data, QueryData{
		fields: ['id']
		data:   [Primitive(9)]
		kinds:  [.eq]
	})
	assert sql == 'UPDATE "users" SET "name" = CASE "id" WHEN $1 THEN $2 WHEN $3 THEN $4 ELSE "name" END WHERE "id" = $5;', sql
}

fn test_orm_stmt_gen_delete_and_unary_where() {
	table := sqlgen_test_table()
	where := QueryData{
		fields: ['name', 'age']
		kinds:  [.is_null, .gt]
		data:   [Primitive(18)]
		is_and: [true]
	}
	sql, _ := orm_stmt_gen(.sqlite, table, '"', .delete, true, '?', 1, QueryData{}, where)
	// The unary IS NULL predicate takes no bind value, so the next marker stays ?1.
	assert sql == 'DELETE FROM "users" WHERE "name" IS NULL AND "age" > ?1;', sql
}

fn test_orm_stmt_gen_expands_in_array_and_parentheses() {
	table := sqlgen_test_table()
	ids := [1, 2, 3]
	where := QueryData{
		fields:      ['id', 'age']
		kinds:       [.in, .ge]
		data:        [Primitive(ids), Primitive(21)]
		is_and:      [false]
		parentheses: [[0, 1]]
	}
	sql, _ := orm_stmt_gen(.sqlite, table, '"', .delete, true, '$', 4, QueryData{}, where)
	assert sql.contains('( "id" IN ($4, $5, $6) OR "age" >= $7 )'), sql
}

fn test_orm_select_gen_fields_distinct_and_aggregates() {
	table := sqlgen_test_table()
	cfg := SelectConfig{
		table:  table
		fields: ['id', 'name']
	}
	assert orm_select_gen(cfg, '"', false, '?', 1, QueryData{}) == 'SELECT "id", "name" FROM "users";'

	distinct := SelectConfig{
		table:        table
		fields:       ['name']
		has_distinct: true
	}
	assert orm_select_gen(distinct, '"', false, '?', 1, QueryData{}) == 'SELECT DISTINCT "name" FROM "users";'

	count := SelectConfig{
		table:          table
		aggregate_kind: .count
	}
	assert orm_select_gen(count, '"', false, '?', 1, QueryData{}) == 'SELECT COUNT(*) FROM "users";'

	sum := SelectConfig{
		table:           table
		aggregate_kind:  .sum
		aggregate_field: 'age'
	}
	assert orm_select_gen(sum, '"', false, '?', 1, QueryData{}) == 'SELECT SUM("age") FROM "users";'

	avg := SelectConfig{
		table:           table
		aggregate_kind:  .avg
		aggregate_field: 'age'
	}
	assert orm_select_gen(avg, '"', false, '?', 1, QueryData{}) == 'SELECT AVG("age") FROM "users";'
}

fn test_orm_select_gen_joins_not_order_limit_offset() {
	mut cfg := SelectConfig{
		table:      sqlgen_test_table()
		fields:     ['id']
		has_where:  true
		has_order:  true
		order:      'id'
		order_type: .desc
		has_limit:  true
		has_offset: true
	}
	cfg.joins << JoinConfig{
		kind:         .left
		table:        new_table('pets', [])
		on_left_col:  'id'
		on_right_col: 'owner_id'
	}
	cfg.joins << JoinConfig{
		kind:          .full_outer
		table:         new_table('toys', [])
		on_left_table: 'pets'
		on_left_col:   'id'
		on_right_col:  'pet_id'
	}
	where := QueryData{
		fields: ['id']
		data:   [Primitive(1)]
		kinds:  [.eq]
	}
	sql := orm_select_gen(cfg, '"', true, '?', 3, where)
	assert sql == 'SELECT "id" FROM "users" LEFT JOIN "pets" ON "users"."id" = "pets"."owner_id" FULL OUTER JOIN "toys" ON "pets"."id" = "toys"."pet_id" WHERE "id" = ?3 ORDER BY "id" DESC LIMIT ?4 OFFSET ?5;', sql
}

fn test_orm_select_gen_vsql_and_mssql_limit_spellings() {
	mut cfg := SelectConfig{
		table:      sqlgen_test_table()
		fields:     ['id']
		has_where:  true
		has_limit:  true
		has_offset: true
	}
	where := QueryData{
		fields: ['id']
		data:   [Primitive(1)]
		kinds:  [.eq]
	}
	vsql := orm_select_gen_with_dialect(.vsql, cfg, '"', true, '?', 1, where)
	assert vsql == 'SELECT "id" FROM "users" WHERE "id" = ?1 OFFSET ?3 ROWS FETCH FIRST ?2 ROWS ONLY;', vsql

	mssql := orm_select_gen_with_dialect(.mssql, cfg, '"', true, '?', 1, where)
	assert mssql == 'SELECT "id" FROM "users" WHERE "id" = ?1 ORDER BY (SELECT NULL) OFFSET ?3 ROWS FETCH NEXT ?2 ROWS ONLY;', mssql

	mut offset_only := SelectConfig{
		table:      sqlgen_test_table()
		fields:     ['id']
		has_offset: true
	}
	assert orm_select_gen_with_dialect(.mssql, offset_only, '"', false, '?', 1,
		QueryData{}) == 'SELECT "id" FROM "users" ORDER BY (SELECT NULL) OFFSET ? ROWS;'
	assert orm_select_gen_with_dialect(.sqlite, offset_only, '"', false, '?', 1,
		QueryData{}) == 'SELECT "id" FROM "users" LIMIT -1 OFFSET ?;'
	assert orm_select_gen_with_dialect(.mysql, offset_only, '"', false, '?', 1,
		QueryData{}) == 'SELECT "id" FROM "users" LIMIT 18446744073709551615 OFFSET ?;'

	mut distinct_limit := SelectConfig{
		table:        sqlgen_test_table()
		fields:       ['id']
		has_limit:    true
		has_distinct: true
	}
	assert orm_select_gen_with_dialect(.mssql, distinct_limit, '"', false, '?', 1,
		QueryData{}) == 'SELECT DISTINCT "id" FROM "users" ORDER BY 1 OFFSET 0 ROWS FETCH NEXT ? ROWS ONLY;'
}

fn test_orm_select_gen_select_exprs() {
	cfg := SelectConfig{
		table:        sqlgen_test_table()
		fields:       ['name', 'id', 'age']
		select_exprs: ['upper(name)', '', table_qualified_field('users', 'age')]
	}
	sql := orm_select_gen(cfg, '"', false, '?', 1, QueryData{})
	assert sql == 'SELECT upper(name), "id", "users"."age" FROM "users";', sql
}

fn test_orm_table_gen_basic_primary_unique_and_defaults() {
	fields := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'primary' }]
		},
		TableField{
			name:  'email'
			typ:   type_string
			attrs: [VAttribute{ name: 'unique' }]
		},
		TableField{
			name:        'score'
			typ:         type_idx['int']
			default_val: '5'
		},
	]
	sql := orm_table_gen(.sqlite, new_table('users', []), '"', true, 0, fields, sqlgen_test_sql_from_v,
		false)!
	assert sql == 'CREATE TABLE IF NOT EXISTS "users" ("id" INTEGER NOT NULL, "email" TEXT NOT NULL, "score" INTEGER DEFAULT 5 NOT NULL, PRIMARY KEY("id"), UNIQUE("email"));', sql
}

fn test_orm_table_gen_skips_fields_and_arrays() {
	fields := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'primary' }]
		},
		TableField{
			name:  'skipped'
			typ:   type_string
			attrs: [VAttribute{ name: 'skip' }]
		},
		TableField{
			name:  'skipped_sql'
			typ:   type_string
			attrs: [
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     '-'
					kind:    .string
				},
			]
		},
		TableField{
			name:   'tags'
			typ:    type_string
			is_arr: true
		},
		TableField{
			name:     'optional'
			typ:      type_string
			nullable: true
		},
	]
	sql := orm_table_gen(.sqlite, new_table('users', []), '"', true, 0, fields, sqlgen_test_sql_from_v,
		false)!
	assert sql == 'CREATE TABLE IF NOT EXISTS "users" ("id" INTEGER NOT NULL, "optional" TEXT, PRIMARY KEY("id"));', sql
}

fn test_orm_table_gen_sql_names_and_types() {
	fields := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'primary' }]
		},
		TableField{
			name:  'renamed'
			typ:   type_idx['int']
			attrs: [
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'custom_name'
					kind:    .string
				},
			]
		},
		TableField{
			name:  'serial_field'
			typ:   type_idx['int']
			attrs: [
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		TableField{
			name:  'overridden_type'
			typ:   type_idx['int']
			attrs: [
				VAttribute{
					name:    'sql_type'
					has_arg: true
					arg:     'BIGINT'
					kind:    .string
				},
			]
		},
	]
	sql := orm_table_gen(.sqlite, new_table('users', []), '"', true, 0, fields, sqlgen_test_sql_from_v,
		false)!
	assert sql.contains('"custom_name" INTEGER NOT NULL'), sql
	assert sql.contains('"serial_field" SERIAL NOT NULL'), sql
	assert sql.contains('"overridden_type" BIGINT NOT NULL'), sql
}

fn test_orm_table_gen_references() {
	fields := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'primary' }]
		},
		TableField{
			name:  'paid_id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'references' }]
		},
		TableField{
			name:  'owner_id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'references' }]
		},
		TableField{
			name:  'tag_id'
			typ:   type_idx['int']
			attrs: [
				VAttribute{
					name:    'references'
					has_arg: true
					arg:     'tags(code)'
					kind:    .string
				},
			]
		},
	]
	sql := orm_table_gen(.sqlite, new_table('items', []), '"', false, 0, fields,
		sqlgen_test_sql_from_v, false)!
	assert sql.contains('"paid_id" INTEGER REFERENCES "paid"("id")'), sql
	assert sql.contains('"owner_id" INTEGER REFERENCES "owner"("id")'), sql
	assert sql.contains('"tag_id" INTEGER REFERENCES "tags"("code")'), sql
}

fn test_orm_table_gen_reference_errors() {
	implicit := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'primary' }]
		},
		TableField{
			name:  'owner'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'references' }]
		},
	]
	if _ := orm_table_gen(.sqlite, new_table('items', []), '"', false, 0, implicit,
		sqlgen_test_sql_from_v, false)
	{
		assert false, 'implicit references require an _id field'
	} else {
		assert err.msg().contains("ends with '_id'")
	}
	malformed := [
		TableField{
			name:  'tag_id'
			typ:   type_idx['int']
			attrs: [
				VAttribute{
					name:    'references'
					has_arg: true
					arg:     'tags(code'
					kind:    .string
				},
			]
		},
	]
	if _ := orm_table_gen(.sqlite, new_table('items', []), '"', false, 0, malformed,
		sqlgen_test_sql_from_v, false)
	{
		assert false, 'malformed explicit references must fail'
	} else {
		assert err.msg().contains('tablename(field_id)')
	}
}

fn test_orm_table_gen_unique_groups_and_indexes() {
	fields := [
		TableField{
			name:  'tenant'
			typ:   type_idx['int']
			attrs: [
				VAttribute{
					name:    'unique'
					has_arg: true
					arg:     'tenant_pair'
					kind:    .string
				},
			]
		},
		TableField{
			name:  'code'
			typ:   type_string
			attrs: [
				VAttribute{
					name:    'unique'
					has_arg: true
					arg:     'tenant_pair'
					kind:    .string
				},
				VAttribute{
					name:    'unique'
					has_arg: true
					arg:     '40'
					kind:    .number
				},
			]
		},
	]
	table := new_table('items', [
		VAttribute{
			name:    'index'
			has_arg: true
			arg:     'tenant, code'
			kind:    .string
		},
	])
	mysql := orm_table_gen(.mysql, table, '`', false, 100, fields, sqlgen_test_sql_from_v,
		false)!
	assert mysql.contains('/* tenant_pair */UNIQUE(`tenant`, `code`)'), mysql
	assert mysql.contains('UNIQUE(`code`(40))'), mysql
	assert mysql.contains(', INDEX `idx_items` (`tenant`,`code`)'), mysql
	assert !mysql.contains('CREATE INDEX')

	pg := orm_table_gen(.pg, table, '"', false, 100, fields, sqlgen_test_sql_from_v, false)!
	assert pg.contains('\nCREATE INDEX IF NOT EXISTS "idx_items" ON "items" ("tenant","code");'), pg
}

fn test_orm_table_gen_unique_default_length_and_comments() {
	fields := [
		TableField{
			name:  'email'
			typ:   type_string
			attrs: [
				VAttribute{ name: 'unique' },
				VAttribute{
					name:    'comment'
					has_arg: true
					arg:     "owner's email"
					kind:    .string
				},
			]
		},
	]
	table := new_table('users', [
		VAttribute{
			name:    'comment'
			has_arg: true
			arg:     'user "accounts"'
			kind:    .string
		},
	])
	mysql := orm_table_gen(.mysql, table, '`', false, 64, fields, sqlgen_test_sql_from_v,
		false)!
	assert mysql.contains('UNIQUE(`email`(64))'), mysql
	assert mysql.contains("COMMENT 'owner''s email'"), mysql
	assert mysql.ends_with(') COMMENT = \'user "accounts"\';'), mysql

	pg := orm_table_gen(.pg, table, '"', false, 64, fields, sqlgen_test_sql_from_v, false)!
	assert pg.contains('\nCOMMENT ON TABLE "users" IS \'user "accounts"\';'), pg
	assert pg.contains('\nCOMMENT ON COLUMN "users"."email" IS \'owner\'\'s email\';'), pg

	quoted := new_table('users', [
		VAttribute{
			name:    'comment'
			has_arg: true
			arg:     "the owner's accounts"
			kind:    .string
		},
	])
	quoted_mysql := orm_table_gen(.mysql, quoted, '`', false, 64, fields, sqlgen_test_sql_from_v,
		false)!
	assert quoted_mysql.ends_with(") COMMENT = 'the owner''s accounts';"), quoted_mysql
	quoted_pg := orm_table_gen(.pg, quoted, '"', false, 64, fields, sqlgen_test_sql_from_v, false)!
	assert quoted_pg.contains('\nCOMMENT ON TABLE "users" IS \'the owner\'\'s accounts\';'), quoted_pg
}

fn test_orm_table_statements_keep_quoted_semicolons() {
	table := new_table('notes', [
		VAttribute{ name: 'comment', has_arg: true, arg: "owner's; notes", kind: .string },
		VAttribute{ name: 'index', has_arg: true, arg: 'sep', kind: .string },
	])
	fields := [
		TableField{
			name:  'sep'
			typ:   type_string
			attrs: [
				VAttribute{ name: 'default', has_arg: true, arg: "';'", kind: .string },
				VAttribute{ name: 'comment', has_arg: true, arg: 'a;\nb', kind: .string },
			]
		},
	]
	statements := orm_table_statements(.pg, table, '"', true, 0, fields, sqlgen_test_sql_from_v, false)!
	assert statements == [
		'CREATE TABLE IF NOT EXISTS "notes" ("sep" TEXT DEFAULT \';\' NOT NULL);',
		'COMMENT ON TABLE "notes" IS \'owner\'\'s; notes\';',
		'COMMENT ON COLUMN "notes"."sep" IS \'a;\nb\';',
		'CREATE INDEX IF NOT EXISTS "idx_notes" ON "notes" ("sep");',
	]
	assert orm_table_gen(.pg, table, '"', true, 0, fields, sqlgen_test_sql_from_v, false)! == statements.join('\n')
}

fn test_orm_table_gen_default_literals() {
	fields := [
		TableField{
			name:  'literal'
			typ:   type_string
			attrs: [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     "`it's`"
					kind:    .string
				},
			]
		},
		TableField{
			name:  'raw'
			typ:   type_string
			attrs: [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     'CURRENT_TIME'
					kind:    .plain
				},
			]
		},
		TableField{
			name:  'empty'
			typ:   type_string
			attrs: [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     ''
					kind:    .string
				},
			]
		},
	]
	sql := orm_table_gen(.sqlite, new_table('items', []), '"', true, 0, fields,
		sqlgen_test_sql_from_v, false)!
	assert sql.contains('"literal" TEXT DEFAULT \'it\'\'s\' NOT NULL'), sql
	assert sql.contains('"raw" TEXT DEFAULT CURRENT_TIME NOT NULL'), sql
	assert sql.contains('"empty" TEXT DEFAULT \'\' NOT NULL'), sql

	backslash := [
		TableField{
			name:  'path'
			typ:   type_string
			attrs: [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     '`C:\\tmp`'
					kind:    .string
				},
			]
		},
	]
	if _ := orm_table_gen(.mysql, new_table('items', []), '`', true, 0, backslash,
		sqlgen_test_sql_from_v, false)
	{
		assert false, 'mysql backslash default must be rejected'
	} else {
		assert err.msg().contains('NO_BACKSLASH_ESCAPES')
	}
}

fn test_orm_table_gen_unknown_type_and_struct_reference() {
	unknown := [
		TableField{
			name: 'weird'
			typ:  typeof[Row]().idx
		},
	]
	if _ := orm_table_gen(.sqlite, new_table('items', []), '"', false, 0, unknown,
		sqlgen_test_sql_from_v, false)
	{
		assert false, 'unknown type must fail'
	} else {
		assert err.msg().contains('requires a primary key field')
	}

	with_primary := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'primary' }]
		},
		TableField{
			name: 'related'
			typ:  typeof[Row]().idx
		},
	]
	sql := orm_table_gen(.sqlite, new_table('items', []), '"', false, 0, with_primary,
		sqlgen_test_sql_from_v, false)!
	assert sql.contains('"related_id" INTEGER'), sql
}

fn test_orm_table_gen_vsql_and_mssql_alternative() {
	fields := [
		TableField{
			name:  'id'
			typ:   type_idx['int']
			attrs: [VAttribute{ name: 'primary' }]
		},
	]
	vsql := orm_table_gen(.vsql, new_table('items', []), '"', false, 0, fields,
		sqlgen_test_sql_from_v, false)!
	assert vsql.starts_with('CREATE TABLE "items" ('), vsql
	mssql := orm_table_gen(.mssql, new_table('items', []), '"', false, 0, fields,
		sqlgen_test_sql_from_v, true)!
	assert mssql.starts_with('IF NOT EXISTS (SELECT * FROM sysobjects WHERE name=\'items\' and xtype=\'U\') CREATE TABLE "items" ('), mssql
}

fn test_parse_table_attr_fields_validation() {
	table := new_table('items', [])
	valid := ['id', 'name']
	parsed := parse_table_attr_fields(table, VAttribute{
		name:    'index'
		has_arg: true
		arg:     ' id, name, id '
		kind:    .string
	}, valid)!
	assert parsed == ['id', 'name']

	for attr in [
		VAttribute{
			name: 'index'
		},
		VAttribute{
			name:    'index'
			has_arg: true
			arg:     'id,,name'
			kind:    .string
		},
		VAttribute{
			name:    'index'
			has_arg: true
			arg:     'missing'
			kind:    .string
		},
	] {
		if _ := parse_table_attr_fields(table, attr, valid) {
			assert false, 'invalid ${attr} must fail'
		}
	}
}
