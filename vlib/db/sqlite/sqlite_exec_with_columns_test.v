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
