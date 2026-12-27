// vtest retry: 3
import orm

const stmt_table = orm.Table{
	name: 'Test'
}

const stmt_columns = orm.QueryData{
	fields: ['test', 'a']
}

const stmt_where_and = orm.QueryData{
	fields: ['id', 'name']
	kinds:  [.ge, .eq]
	is_and: [true]
}

const stmt_where_or = orm.QueryData{
	...stmt_where_and
	is_and: [false]
}

fn test_orm_stmt_gen_update() {
	query_and, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .update, true, '?', 0, stmt_columns, stmt_where_and)
	assert query_and == "UPDATE 'Test' SET 'test' = ?0, 'a' = ?1 WHERE 'id' >= ?2 AND 'name' = ?3;"

	query_or, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .update, true, '?', 0, stmt_columns, stmt_where_or)
	assert query_or == "UPDATE 'Test' SET 'test' = ?0, 'a' = ?1 WHERE 'id' >= ?2 OR 'name' = ?3;"
}

fn test_orm_stmt_gen_insert() {
	query, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .insert, true, '?', 0, stmt_columns, orm.QueryData{})
	assert query == "INSERT INTO 'Test' ('test', 'a') VALUES (?0, ?1);"
}

fn test_orm_stmt_gen_bulk_insert() {
	rows := orm.QueryData{
		fields:     ['name', 'age']
		data:       [orm.Primitive('Alice'), orm.Primitive(25), orm.Primitive('Bob'),
			orm.Primitive(30)]
		batch_rows: 2
	}
	query, converted := orm.orm_stmt_gen(.default, stmt_table, "'", .insert, true, '?', 0, rows, orm.QueryData{})
	assert query == "INSERT INTO 'Test' ('name', 'age') VALUES (?0, ?1), (?2, ?3);"
	assert converted.data.len == 4

	pg_query, _ := orm.orm_stmt_gen(.pg, stmt_table, '"', .insert, true, '$', 1, rows, orm.QueryData{})
	assert pg_query == 'INSERT INTO "Test" ("name", "age") VALUES ($1, $2), ($3, $4);'

	mysql_query, _ := orm.orm_stmt_gen(.mysql, stmt_table, '`', .insert, false, '?', 1, rows, orm.QueryData{})
	assert mysql_query == 'INSERT INTO `Test` (`name`, `age`) VALUES (?, ?), (?, ?);'
}

fn test_orm_stmt_gen_bulk_update() {
	matching_ids := orm.QueryData{
		fields: ['id', 'id']
		data:   [orm.Primitive(1), orm.Primitive(2)]
		kinds:  [.eq, .eq]
		is_and: [false]
	}
	name_updates := orm.QueryData{
		fields:     ['name']
		data:       [orm.Primitive(1), orm.Primitive('Alice'), orm.Primitive(2), orm.Primitive('Bob')]
		batch_rows: 2
		batch_key:  'id'
	}
	query, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .update, true, '?', 0, orm.QueryData{
		fields:     ['name', 'age']
		data:       [orm.Primitive(1), orm.Primitive('Alice'), orm.Primitive(2), orm.Primitive('Bob'),
			orm.Primitive(1), orm.Primitive(25), orm.Primitive(2), orm.Primitive(30)]
		batch_rows: 2
		batch_key:  'id'
	}, matching_ids)
	assert query == "UPDATE 'Test' SET 'name' = CASE 'id' WHEN ?0 THEN ?1 WHEN ?2 THEN ?3 ELSE 'name' END, 'age' = CASE 'id' WHEN ?4 THEN ?5 WHEN ?6 THEN ?7 ELSE 'age' END WHERE 'id' = ?8 OR 'id' = ?9;"

	pg_query, _ := orm.orm_stmt_gen(.pg, stmt_table, '"', .update, true, '$', 1, name_updates, matching_ids)
	assert pg_query == 'UPDATE "Test" SET "name" = CASE "id" WHEN $1 THEN $2 WHEN $3 THEN $4 ELSE "name" END WHERE "id" = $5 OR "id" = $6;'

	mysql_query, _ := orm.orm_stmt_gen(.mysql, stmt_table, '`', .update, false, '?', 1, name_updates, matching_ids)
	assert mysql_query == 'UPDATE `Test` SET `name` = CASE `id` WHEN ? THEN ? WHEN ? THEN ? ELSE `name` END WHERE `id` = ? OR `id` = ?;'
}

fn test_orm_stmt_gen_insert_default_values_pg() {
	query, converted := orm.orm_stmt_gen(.pg, stmt_table, "'", .insert, true, '$', 1, orm.QueryData{
		fields:      ['id', 'example']
		data:        [orm.Primitive(0), orm.Primitive('')]
		types:       []
		kinds:       []
		auto_fields: [0, 1]
	}, orm.QueryData{})
	assert query == "INSERT INTO 'Test' DEFAULT VALUES;"
	assert converted.fields.len == 0
	assert converted.data.len == 0
}

fn test_orm_stmt_gen_insert_default_values_mysql() {
	query, converted := orm.orm_stmt_gen(.mysql, stmt_table, '`', .insert, false, '?', 1, orm.QueryData{
		fields:      ['id']
		data:        [orm.Primitive(0)]
		auto_fields: [0]
	}, orm.QueryData{})
	assert query == 'INSERT INTO `Test` () VALUES ();'
	assert converted.fields.len == 0
	assert converted.data.len == 0

	bulk_query, bulk_converted := orm.orm_stmt_gen(.mysql, stmt_table, '`', .insert, false, '?', 1, orm.QueryData{
		fields:      ['id']
		data:        [orm.Primitive(0), orm.Primitive(0), orm.Primitive(0)]
		auto_fields: [0]
		batch_rows:  3
	}, orm.QueryData{})
	assert bulk_query == 'INSERT INTO `Test` () VALUES (), (), ();'
	assert bulk_converted.fields.len == 0
	assert bulk_converted.data.len == 0
}

fn test_orm_stmt_gen_h2_insert_default_values() {
	query, _ :=
		orm.orm_stmt_gen(.h2, stmt_table, '"', .insert, false, '?', 1, orm.QueryData{}, orm.QueryData{})
	assert query == 'INSERT INTO "Test" DEFAULT VALUES;'
}

fn test_orm_stmt_gen_delete() {
	query_and, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .delete, true, '?', 0, stmt_columns, stmt_where_and)
	assert query_and == "DELETE FROM 'Test' WHERE 'id' >= ?0 AND 'name' = ?1;"

	query_or, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .delete, true, '?', 0, stmt_columns, stmt_where_or)
	assert query_or == "DELETE FROM 'Test' WHERE 'id' >= ?0 OR 'name' = ?1;"
}

fn test_orm_stmt_gen_where_unary_before_array() {
	query, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .delete, true, '?', 0, orm.QueryData{}, orm.QueryData{
		fields: ['deleted_at', 'tenant_id']
		data:   [orm.Primitive([orm.Primitive(1), orm.Primitive(2)])]
		kinds:  [.is_null, .in]
		is_and: [true]
	})
	assert query == "DELETE FROM 'Test' WHERE 'deleted_at' IS NULL AND 'tenant_id' IN (?0, ?1);"
}

fn test_orm_stmt_gen_where_typed_array() {
	query, _ := orm.orm_stmt_gen(.default, stmt_table, "'", .delete, true, '?', 0, orm.QueryData{}, orm.QueryData{
		fields: ['tenant_id']
		data:   [orm.Primitive([1, 2])]
		kinds:  [.in]
	})
	assert query == "DELETE FROM 'Test' WHERE 'tenant_id' IN (?0, ?1);"
}

const base_select_config = orm.SelectConfig{
	table:  orm.Table{
		name: 'test_table'
	}
	fields: ['id', 'test', 'abc']
}

const select_where_abc_and_test = orm.QueryData{
	fields: ['abc', 'test']
	kinds:  [.eq, .gt]
	is_and: [true]
}

fn test_orm_select_gen() {
	query := orm.orm_select_gen(base_select_config, "'", true, '?', 0, orm.QueryData{})

	assert query == "SELECT 'id', 'test', 'abc' FROM 'test_table';"
}

fn test_orm_select_gen_with_limit() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_limit: true
	}, "'", true, '?', 0, orm.QueryData{})

	assert query == "SELECT 'id', 'test', 'abc' FROM 'test_table' LIMIT ?0;"
}

fn test_orm_select_gen_with_where() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_where: true
	}, "'", true, '?', 0, select_where_abc_and_test)

	assert query == "SELECT 'id', 'test', 'abc' FROM 'test_table' WHERE 'abc' = ?0 AND 'test' > ?1;"
}

fn test_orm_select_gen_preserves_embedded_column_dot() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_where: true
	}, "'", true, '?', 0, orm.QueryData{
		fields: ['Coordinates.latitude']
		kinds:  [.eq]
	})

	assert query == "SELECT 'id', 'test', 'abc' FROM 'test_table' WHERE 'Coordinates.latitude' = ?0;"
}

fn test_orm_select_gen_with_order() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_order:  true
		order_type: .desc
	}, "'", true, '?', 0, orm.QueryData{})

	assert query == "SELECT 'id', 'test', 'abc' FROM 'test_table' ORDER BY '' DESC;"
}

fn test_orm_select_gen_with_offset() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_offset: true
	}, "'", true, '?', 0, orm.QueryData{})

	assert query == "SELECT 'id', 'test', 'abc' FROM 'test_table' OFFSET ?0;"
}

fn test_orm_select_gen_with_all() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_limit:  true
		has_order:  true
		order_type: .desc
		has_offset: true
		has_where:  true
	}, "'", true, '?', 0, select_where_abc_and_test)

	assert query == "SELECT 'id', 'test', 'abc' FROM 'test_table' WHERE 'abc' = ?0 AND 'test' > ?1 ORDER BY '' DESC LIMIT ?2 OFFSET ?3;"
}

fn test_orm_select_gen_with_distinct() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_distinct: true
	}, "'", true, '?', 0, orm.QueryData{})

	assert query == "SELECT DISTINCT 'id', 'test', 'abc' FROM 'test_table';"
}

fn test_orm_select_gen_with_distinct_and_where() {
	query := orm.orm_select_gen(orm.SelectConfig{
		...base_select_config
		has_distinct: true
		has_where:    true
	}, "'", true, '?', 0, orm.QueryData{
		fields: ['abc']
		kinds:  [.eq]
		is_and: []
	})

	assert query == "SELECT DISTINCT 'id', 'test', 'abc' FROM 'test_table' WHERE 'abc' = ?0;"
}

fn test_orm_select_gen_with_sum() {
	query := orm.orm_select_gen(orm.SelectConfig{
		table:           orm.Table{
			name: 'test_table'
		}
		aggregate_kind:  .sum
		aggregate_field: 'age'
		fields:          ['age']
		types:           [orm.type_idx['int']]
	}, "'", true, '?', 0, orm.QueryData{})

	assert query == "SELECT SUM('age') FROM 'test_table';"
}

fn test_orm_select_gen_with_avg_and_where() {
	query := orm.orm_select_gen(orm.SelectConfig{
		table:           orm.Table{
			name: 'test_table'
		}
		aggregate_kind:  .avg
		aggregate_field: 'score'
		fields:          ['score']
		types:           [orm.type_idx['f64']]
		has_where:       true
	}, "'", true, '?', 0, orm.QueryData{
		fields: ['abc']
		kinds:  [.eq]
		is_and: []
	})

	assert query == "SELECT AVG('score') FROM 'test_table' WHERE 'abc' = ?0;"
}

fn test_orm_select_gen_with_count() {
	query := orm.orm_select_gen(orm.SelectConfig{
		table:          orm.Table{
			name: 'test_table'
		}
		aggregate_kind: .count
		types:          [orm.type_idx['int']]
	}, "'", true, '?', 0, orm.QueryData{})

	assert query == "SELECT COUNT(*) FROM 'test_table';"
}

fn test_orm_table_gen() {
	table := orm.Table{
		name: 'test_table'
	}
	query := orm.orm_table_gen(.default, table, "'", true, 0, [
		orm.TableField{
			name:        'id'
			typ:         typeof[int]().idx
			default_val: '10'
			nullable:    true
			attrs:       [
				VAttribute{
					name: 'primary'
				},
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		orm.TableField{
			name:     'test'
			typ:      typeof[string]().idx
			nullable: true
		},
		orm.TableField{
			name:        'abc'
			typ:         typeof[i64]().idx
			nullable:    true
			default_val: '6754'
		},
	], sql_type_from_v, false) or { panic(err) }
	assert query == "CREATE TABLE IF NOT EXISTS 'test_table' ('id' SERIAL DEFAULT 10, 'test' TEXT, 'abc' INT64 DEFAULT 6754, PRIMARY KEY('id'));"

	alt_query := orm.orm_table_gen(.default, table, "'", true, 0, [
		orm.TableField{
			name:        'id'
			typ:         typeof[int]().idx
			nullable:    true
			default_val: '10'
			attrs:       [
				VAttribute{
					name: 'primary'
				},
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		orm.TableField{
			name:     'test'
			typ:      typeof[string]().idx
			nullable: true
		},
		orm.TableField{
			name:        'abc'
			typ:         typeof[i64]().idx
			nullable:    true
			default_val: '6754'
		},
	], sql_type_from_v, true) or { panic(err) }
	assert alt_query == "IF NOT EXISTS (SELECT * FROM sysobjects WHERE name='test_table' and xtype='U') CREATE TABLE 'test_table' ('id' SERIAL DEFAULT 10, 'test' TEXT, 'abc' INT64 DEFAULT 6754, PRIMARY KEY('id'));"

	unique_query := orm.orm_table_gen(.default, table, "'", true, 0, [
		orm.TableField{
			name:        'id'
			typ:         typeof[int]().idx
			nullable:    true
			default_val: '10'
			attrs:       [
				VAttribute{
					name: 'primary'
				},
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		orm.TableField{
			name:  'test'
			typ:   typeof[string]().idx
			attrs: [
				VAttribute{
					name: 'unique'
				},
			]
		},
		orm.TableField{
			name:        'abc'
			typ:         typeof[i64]().idx
			default_val: '6754'
		},
	], sql_type_from_v, false) or { panic(err) }
	assert unique_query == "CREATE TABLE IF NOT EXISTS 'test_table' ('id' SERIAL DEFAULT 10, 'test' TEXT NOT NULL, 'abc' INT64 DEFAULT 6754 NOT NULL, PRIMARY KEY('id'), UNIQUE('test'));"

	mult_unique_query := orm.orm_table_gen(.default, table, "'", true, 0, [
		orm.TableField{
			name:        'id'
			typ:         typeof[int]().idx
			nullable:    true
			default_val: '10'
			attrs:       [
				VAttribute{
					name: 'primary'
				},
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		orm.TableField{
			name:     'test'
			typ:      typeof[string]().idx
			nullable: true
			attrs:    [
				VAttribute{
					name:    'unique'
					has_arg: true
					arg:     'test'
					kind:    .string
				},
			]
		},
		orm.TableField{
			name:        'abc'
			typ:         typeof[i64]().idx
			nullable:    true
			default_val: '6754'
			attrs:       [
				VAttribute{
					name:    'unique'
					has_arg: true
					arg:     'test'
					kind:    .string
				},
			]
		},
	], sql_type_from_v, false) or { panic(err) }
	assert mult_unique_query == "CREATE TABLE IF NOT EXISTS 'test_table' ('id' SERIAL DEFAULT 10, 'test' TEXT, 'abc' INT64 DEFAULT 6754, /* test */UNIQUE('test', 'abc'), PRIMARY KEY('id'));"

	references_query := orm.orm_table_gen(.default, table, '"', true, 0, [
		orm.TableField{
			name:  'id'
			typ:   typeof[int]().idx
			attrs: [
				VAttribute{
					name: 'primary'
				},
			]
		},
		orm.TableField{
			name:  'member_id'
			typ:   typeof[int]().idx
			attrs: [
				VAttribute{
					name:    'references'
					has_arg: true
					arg:     'Members(id)'
					kind:    .string
				},
			]
		},
		orm.TableField{
			name:  'owner_id'
			typ:   typeof[int]().idx
			attrs: [
				VAttribute{
					name:    'references'
					has_arg: true
					arg:     'Owners'
					kind:    .string
				},
			]
		},
		orm.TableField{
			name:  'color_id'
			typ:   typeof[int]().idx
			attrs: [
				VAttribute{
					name: 'references'
				},
			]
		},
	], sql_type_from_v, false) or { panic(err) }
	assert references_query == 'CREATE TABLE IF NOT EXISTS "test_table" ("id" INT NOT NULL, "member_id" INT REFERENCES "Members"("id"), "owner_id" INT REFERENCES "Owners"("id"), "color_id" INT REFERENCES "color"("id"), PRIMARY KEY("id"));'

	table_with_unique := orm.Table{
		name:  'test_table'
		attrs: [
			VAttribute{
				name:    'unique_key'
				has_arg: true
				arg:     'test, abc'
				kind:    .string
			},
		]
	}
	table_unique_query := orm.orm_table_gen(.default, table_with_unique, "'", true, 0, [
		orm.TableField{
			name:        'id'
			typ:         typeof[int]().idx
			nullable:    true
			default_val: '10'
			attrs:       [
				VAttribute{
					name: 'primary'
				},
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		orm.TableField{
			name:     'test'
			typ:      typeof[string]().idx
			nullable: true
		},
		orm.TableField{
			name:        'abc'
			typ:         typeof[i64]().idx
			nullable:    true
			default_val: '6754'
		},
	], sql_type_from_v, false) or { panic(err) }
	assert table_unique_query == "CREATE TABLE IF NOT EXISTS 'test_table' ('id' SERIAL DEFAULT 10, 'test' TEXT, 'abc' INT64 DEFAULT 6754, UNIQUE('test', 'abc'), PRIMARY KEY('id'));"
}

fn test_orm_table_gen_h2() {
	table := orm.Table{
		name:  'test_table'
		attrs: [
			VAttribute{
				name:    'comment'
				has_arg: true
				arg:     'test table'
				kind:    .string
			},
		]
	}
	query := orm.orm_table_gen(.h2, table, '"', true, 0, [
		orm.TableField{
			name:  'id'
			typ:   typeof[int]().idx
			attrs: [
				VAttribute{
					name: 'primary'
				},
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		orm.TableField{
			name:  'name'
			typ:   typeof[string]().idx
			attrs: [
				VAttribute{
					name:    'comment'
					has_arg: true
					arg:     'display name'
					kind:    .string
				},
				VAttribute{
					name: 'index'
				},
			]
		},
	], sql_type_from_v, false) or { panic(err) }
	assert query == 'CREATE TABLE IF NOT EXISTS "test_table" ("id" SERIAL NOT NULL, "name" TEXT NOT NULL, PRIMARY KEY("id"));\nCOMMENT ON TABLE "test_table" IS \'test table\';\nCOMMENT ON COLUMN "test_table"."name" IS \'display name\';\nCREATE INDEX IF NOT EXISTS "idx_test_table" ON "test_table" ("name");'
}

fn test_orm_select_gen_vsql_offset_and_fetch() {
	cfg := orm.SelectConfig{
		...base_select_config
		has_limit:  true
		has_order:  true
		order:      'id'
		order_type: .desc
		has_offset: true
		has_where:  true
	}
	where := orm.QueryData{
		fields: ['abc']
		kinds:  [.eq]
	}
	query := orm.orm_select_gen_with_dialect(.vsql, cfg, '"', true, ':p', 1, where)
	assert query == 'SELECT "id", "test", "abc" FROM "test_table" WHERE "abc" = :p1 ORDER BY "id" DESC OFFSET :p3 ROWS FETCH FIRST :p2 ROWS ONLY;'
	limit_only := orm.orm_select_gen_with_dialect(.vsql, orm.SelectConfig{
		...cfg
		has_offset: false
	}, '"', true, ':p', 1, where)
	assert limit_only == 'SELECT "id", "test", "abc" FROM "test_table" WHERE "abc" = :p1 ORDER BY "id" DESC FETCH FIRST :p2 ROWS ONLY;'
	// Other dialects keep LIMIT/OFFSET, also through the dialect-aware entry point.
	assert orm.orm_select_gen_with_dialect(.pg, cfg, '"', true, '$', 1, where) == orm.orm_select_gen(cfg,
		'"', true, '$', 1, where)
}

fn test_orm_stmt_gen_vsql_update_quotes_infix_column() {
	table := orm.Table{
		name: 'products'
	}
	operand := orm.Primitive(2)
	data := orm.QueryData{
		fields: ['stock']
		data:   [
			orm.Primitive(orm.InfixType{
				name:     'stock'
				operator: .add
				right:    &operand
			}),
		]
	}
	where := orm.QueryData{
		fields: ['id']
		kinds:  [.eq]
	}
	query, returned := orm.orm_stmt_gen(.vsql, table, '"', .update, true, ':p', 1, data, where)
	// vsql folds an undelimited `stock` to `STOCK`, which is not the column.
	assert query == 'UPDATE "products" SET "stock" = "stock" + :p1 WHERE "id" = :p2;'
	expression := returned.data[0] as orm.InfixType
	assert expression.right == &operand
	assert *expression.right == orm.Primitive(2)
	pg_query, _ := orm.orm_stmt_gen(.pg, table, '"', .update, true, '$', 1, data, where)
	assert pg_query == 'UPDATE "products" SET "stock" = stock + $1 WHERE "id" = $2;'
}

fn vsql_test_fields(extra_attrs []VAttribute) []orm.TableField {
	return [
		orm.TableField{
			name:  'id'
			typ:   typeof[int]().idx
			attrs: [
				VAttribute{
					name: 'primary'
				},
				VAttribute{
					name:    'sql'
					has_arg: true
					arg:     'serial'
					kind:    .plain
				},
			]
		},
		orm.TableField{
			name:  'name'
			typ:   typeof[string]().idx
			attrs: extra_attrs
		},
	]
}

fn test_orm_table_gen_vsql() {
	table := orm.Table{
		name: 'test_table'
	}
	query := orm.orm_table_gen(.vsql, table, '"', true, 0, vsql_test_fields([
		VAttribute{
			name: 'index'
		},
	]), sql_type_from_v, false) or { panic(err) }
	// No `IF NOT EXISTS`, and no `CREATE INDEX`, which vsql does not have.
	assert query == 'CREATE TABLE "test_table" ("id" SERIAL NOT NULL, "name" TEXT NOT NULL, PRIMARY KEY("id"));'
}

fn test_orm_table_gen_vsql_constraints() {
	table := orm.Table{
		name: 'test_table'
	}
	attrs := [
		VAttribute{
			name: 'unique'
		},
		VAttribute{
			name:    'unique'
			has_arg: true
			arg:     'group'
			kind:    .string
		},
		VAttribute{
			name:    'default'
			has_arg: true
			arg:     "'x'"
			kind:    .string
		},
		VAttribute{
			name:    'references'
			has_arg: true
			arg:     'other'
			kind:    .string
		},
	]
	expected := [
		'"name" TEXT NOT NULL, PRIMARY KEY("id"), UNIQUE("name")'
		'"name" TEXT NOT NULL, UNIQUE("name"), PRIMARY KEY("id")'
		'"name" TEXT DEFAULT \'x\' NOT NULL, PRIMARY KEY("id")'
		'"name" TEXT REFERENCES "other"("id"), PRIMARY KEY("id")'
	]
	for i, attr in attrs {
		query := orm.orm_table_gen(.vsql, table, '"', true, 0, vsql_test_fields([attr]),
			sql_type_from_v, false) or { panic(err) }
		assert query == 'CREATE TABLE "test_table" ("id" SERIAL NOT NULL, ${expected[i]});'
	}
	unique_key_table := orm.Table{
		name:  'test_table'
		attrs: [
			VAttribute{
				name:    'unique_key'
				has_arg: true
				arg:     'name'
				kind:    .string
			},
		]
	}
	query := orm.orm_table_gen(.vsql, unique_key_table, '"', true, 0, vsql_test_fields([]),
		sql_type_from_v, false) or { panic(err) }
	assert query == 'CREATE TABLE "test_table" ("id" SERIAL NOT NULL, "name" TEXT NOT NULL, UNIQUE("name"), PRIMARY KEY("id"));'
}

fn reset_tenant_filter() {
	orm.configure_tenant_filter(enabled: false, field_name: 'tenant_id')
	orm.clear_current_tenant_id()
}

fn test_apply_tenant_filter_appends_default_field() {
	defer {
		reset_tenant_filter()
	}
	reset_tenant_filter()
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.set_current_tenant_id(77)
	where := orm.QueryData{
		fields: ['id']
		data:   [orm.Primitive(int(11))]
		kinds:  [.eq]
	}
	filtered := orm.apply_tenant_filter(orm.Table{
		name: 'test_table'
	}, where)
	assert filtered.fields == ['id', 'tenant_id']
	assert filtered.data == [orm.Primitive(int(11)), orm.Primitive(int(77))]
	assert filtered.kinds == [.eq, .eq]
	assert filtered.is_and == [true]
}

fn test_apply_tenant_filter_does_not_duplicate_existing_field() {
	defer {
		reset_tenant_filter()
	}
	reset_tenant_filter()
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.set_current_tenant_id(77)
	where := orm.QueryData{
		fields: ['tenant_id']
		data:   [orm.Primitive(int(11))]
		kinds:  [.eq]
	}
	filtered := orm.apply_tenant_filter(orm.Table{
		name: 'test_table'
	}, where)
	assert filtered.fields == ['tenant_id']
	assert filtered.data == [orm.Primitive(int(11))]
	assert filtered.kinds == [.eq]
	assert filtered.is_and == []
}

fn test_apply_tenant_filter_with_table_override_and_ignore() {
	defer {
		reset_tenant_filter()
	}
	reset_tenant_filter()
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.set_current_tenant_id(5)
	with_override := orm.apply_tenant_filter(orm.Table{
		name:  'test_table'
		attrs: [
			VAttribute{
				name:    'tenant_field'
				has_arg: true
				arg:     'company_id'
				kind:    .string
			},
		]
	}, orm.QueryData{})
	assert with_override.fields == ['company_id']
	assert with_override.data == [orm.Primitive(int(5))]
	ignored := orm.apply_tenant_filter(orm.Table{
		name:  'test_table'
		attrs: [
			VAttribute{
				name: 'ignore_tenant_filter'
			},
		]
	}, orm.QueryData{})
	assert ignored.fields == []
	assert ignored.data == []
}

fn test_apply_tenant_filter_wraps_existing_where_clause() {
	defer {
		reset_tenant_filter()
	}
	reset_tenant_filter()
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.set_current_tenant_id(42)
	filtered := orm.apply_tenant_filter(orm.Table{
		name: 'test_table'
	}, orm.QueryData{
		fields: ['a', 'b']
		kinds:  [.eq, .eq]
		is_and: [false]
	})
	assert filtered.fields == ['a', 'b', 'tenant_id']
	assert filtered.is_and == [false, true]
	assert filtered.parentheses.len == 1
	assert filtered.parentheses[0] == [0, 1]
}

fn test_without_tenant_filter_and_with_tenant() {
	defer {
		reset_tenant_filter()
	}
	reset_tenant_filter()
	orm.configure_tenant_filter(field_name: 'tenant_id')
	orm.set_current_tenant_id(10)
	without_filter := orm.without_tenant_filter[orm.QueryData](fn () !orm.QueryData {
		return orm.apply_tenant_filter(orm.Table{
			name: 'test_table'
		}, orm.QueryData{})
	}) or { panic(err) }
	assert without_filter.fields == []

	with_override := orm.with_tenant[orm.QueryData](22, fn () !orm.QueryData {
		return orm.apply_tenant_filter(orm.Table{
			name: 'test_table'
		}, orm.QueryData{})
	}) or { panic(err) }
	assert with_override.fields == ['tenant_id']
	assert with_override.data == [orm.Primitive(int(22))]

	after_scope := orm.apply_tenant_filter(orm.Table{
		name: 'test_table'
	}, orm.QueryData{})
	assert after_scope.data == [orm.Primitive(int(10))]
}

fn sql_type_from_v(typ int) !string {
	return if typ in orm.nums {
		'INT'
	} else if typ in orm.num64 {
		'INT64'
	} else if typ in orm.float {
		'DOUBLE'
	} else if typ == orm.type_string {
		'TEXT'
	} else if typ == orm.serial {
		'SERIAL'
	} else {
		error('Unknown type ${typ}')
	}
}

fn test_orm_table_gen_string_defaults() {
	table := orm.Table{
		name: 'test_table'
	}
	// A backtick delimited `default:` value is a plain string, and has to be
	// emitted as a quoted SQL literal (see https://github.com/vlang/v/issues/27987).
	// Everything else stays verbatim SQL, so that `CURRENT_TIME`, `gen_random_uuid()`
	// etc keep working.
	query := orm.orm_table_gen(.default, table, "'", true, 0, [
		orm.TableField{
			name:     'home_path'
			typ:      typeof[string]().idx
			nullable: true
			attrs:    [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     '`/dashboard`'
					kind:    .string
				},
			]
		},
		orm.TableField{
			name:     'method'
			typ:      typeof[string]().idx
			nullable: true
			attrs:    [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     '`POST`'
					kind:    .string
				},
			]
		},
		orm.TableField{
			name:     'quoted'
			typ:      typeof[string]().idx
			nullable: true
			attrs:    [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     "`o'brien`"
					kind:    .string
				},
			]
		},
		orm.TableField{
			name:     'empty'
			typ:      typeof[string]().idx
			nullable: true
			attrs:    [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     '``'
					kind:    .string
				},
			]
		},
		orm.TableField{
			name:     'created_at'
			typ:      typeof[string]().idx
			nullable: true
			attrs:    [
				VAttribute{
					name:    'default'
					has_arg: true
					arg:     'CURRENT_TIMESTAMP'
					kind:    .string
				},
			]
		},
	], sql_type_from_v, false) or { panic(err) }
	assert query == "CREATE TABLE IF NOT EXISTS 'test_table' ('home_path' TEXT DEFAULT '/dashboard', 'method' TEXT DEFAULT 'POST', 'quoted' TEXT DEFAULT 'o''brien', 'empty' TEXT DEFAULT '', 'created_at' TEXT DEFAULT CURRENT_TIMESTAMP);"
}

struct Database {
mut:
	last_query string
}

struct User {
	id   int @[primary; sql: serial]
	name string
}

fn (mut db Database) query(sql_stmt string) ! {
	db.last_query = sql_stmt
}

// select is used internally by V's ORM for processing `SELECT` queries
fn (mut db Database) select(config orm.SelectConfig, _data orm.QueryData, where orm.QueryData) ![][]orm.Primitive {
	// 1. Create query and bind necessary data
	query := orm.orm_select_gen(config, '', true, ':', 1, where)
	db.query(query)!
	return [][]orm.Primitive{}
}

// insert is used internally by V's ORM for processing `INSERT` queries
fn (mut db Database) insert(table orm.Table, data orm.QueryData) ! {
	query, _ := orm.orm_stmt_gen(.sqlite, table, '', .insert, false, '?', 1, data, orm.QueryData{})

	db.query(query)!
}

// update is used internally by V's ORM for processing `UPDATE` queries
fn (mut db Database) update(table orm.Table, data orm.QueryData, where orm.QueryData) ! {
	mut query, _ := orm.orm_stmt_gen(.sqlite, table, '', .update, true, ':', 1, data, where)

	db.query(query)!
}

// delete is used internally by V's ORM for processing `DELETE ` queries
fn (mut db Database) delete(table orm.Table, where orm.QueryData) ! {
	query, _ := orm.orm_stmt_gen(.sqlite, table, '', .delete, true, ':', 1, orm.QueryData{},
		where)

	db.query(query)!
}

// last_id is used internally by V's ORM for post-processing `INSERT` queries
fn (mut db Database) last_id() int {
	return 0
}

// DDL (table creation/destroying etc)
fn sqlite_type_from_v(typ int) !string {
	return if typ in orm.nums || typ in orm.num64 || typ in [orm.serial, orm.time_, orm.enum_] {
		'INTEGER'
	} else if typ in orm.float {
		'REAL'
	} else if typ == orm.type_string {
		'TEXT'
	} else {
		error('Unknown type ${typ}')
	}
}

// create is used internally by V's ORM for processing table creation queries (DDL)
fn (mut db Database) create(table orm.Table, fields []orm.TableField) ! {
	mut query := orm.orm_table_gen(.sqlite, table, '', true, 0, fields, sqlite_type_from_v, false) or {
		return err
	}
	db.query(query)!
}

// drop is used internally by V's ORM for processing table destroying queries (DDL)
fn (mut db Database) drop(table orm.Table) ! {
	query := 'DROP TABLE ${table.name};'
	$if trace_orm ? {
		eprintln('> vsql drop: ${query}')
	}
	db.query(query)!
}

// execute is used internally by V's ORM for executing raw SQL queries
fn (mut db Database) execute(query string) ![]orm.Row {
	db.query(query)!
	return []orm.Row{}
}

fn test_orm_mut_connection() {
	mut db := Database{}

	sql db {
		create table User
	}!

	first_user := User{
		name: 'first'
	}
	second_user := User{
		name: 'second'
	}

	sql db {
		insert first_user into User
		insert second_user into User
	}!

	sql db {
		drop table User
	}!

	assert db.last_query == 'DROP TABLE user;'
}

fn test_orm_execute_on_mock() {
	mut db := Database{}

	result := db.execute('SELECT 1 AS test_val')!
	assert db.last_query == 'SELECT 1 AS test_val'
	assert result.len == 0
}
