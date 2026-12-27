import db.sqlite

fn test_exec_with_columns_distinguishes_empty_queries_from_writes() ! {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	names, rows := db.exec_with_columns('select 1 as a where 0')!
	assert names == ['a']
	assert rows.len == 0
	no_names, no_rows := db.exec_with_columns('create table t (x integer)')!
	assert no_names.len == 0
	assert no_rows.len == 0
	cols, values := db.exec_with_columns('select 2 as b')!
	assert cols == ['b']
	assert values[0].names == cols
	assert values[0].vals == ['2']
}

fn test_rows_distinguish_sql_null_from_empty_values() ! {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	_, rows := db.exec_with_columns("select '' as a, null as b, x'' as c union all select null, '', null")!
	assert rows[0].vals == ['', '', '']
	assert !rows[0].is_null(-1)
	assert !rows[0].is_null(0)
	assert rows[0].is_null(1)
	assert !rows[0].is_null(2)
	assert !rows[0].is_null(3)
	assert rows[1].is_null(0)
	assert !rows[1].is_null(1)
	assert rows[1].is_null(2)
	query := 'select ?, null'
	params := db.exec_param(query, '')!
	assert !params[0].is_null(0)
	assert params[0].is_null(1)
	batch := db.exec_param_many(query, [['']])!
	assert !batch[0].is_null(0)
	assert batch[0].is_null(1)
	stmt := db.prepare_stmt(query)!
	defer { stmt.close() }
	prepared := stmt.exec_param_many([''])!
	assert !prepared[0].is_null(0)
	assert prepared[0].is_null(1)
}
