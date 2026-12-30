// vtest build: db_mysql?
module db

import db.mysql

fn test_mysql_driver_supports_prepared_statements() {
	// No live server is needed to check that the adapter satisfies the
	// interface; the zero connection is never used for I/O here.
	mut concrete := MysqlDriver{
		conn: mysql.DB{}
	}
	mut driver := Driver(concrete)
	assert driver is PrepareDriver, 'the built-in mysql driver must prepare statements'
}

fn test_mysql_rows_to_rows_copies_column_names() {
	result := mysql.RowSet{
		names: ['name', 'status']
		rows:  [
			mysql.Row{
				vals: ['alice', 'active']
			},
		]
	}

	normalized := mysql_row_set_to_rows(result)
	assert normalized.len == 1
	assert normalized[0].names == ['name', 'status']
	assert normalized[0].val(0) == 'alice'
	assert normalized[0].get_string('name') == 'alice'
	assert normalized[0].get_string('status') == 'active'
}

fn test_mysql_stmt_close_after_reset_never_uses_a_stale_handle() {
	mut stmt := MysqlPreparedStmt{
		cache: &MysqlStmtCache{}
		id:    1
	}
	stmt.close()!
	stmt.close()!
	if _ := stmt.exec([]) {
		assert false, 'a closed statement must not prepare a new handle'
	} else {
		assert err.msg() == 'db: prepared statement is closed'
	}
}

fn test_mysql_stmt_reset_and_multi_result_reuse() {
	$if !network ?|| !started_mysqld ? {
		return
	}
	mut database := open_pooled(DriverConfig{
		kind:     .mysql
		host:     '127.0.0.1'
		port:     3306
		username: 'root'
		password: '12345678'
		dbname:   'mysql'
	}, max_open_conns: 1, max_idle_conns: 1)
	defer { database.close() or {} }
	database.exec('CREATE PROCEDURE v_db_stmt_multi(IN n INT)
		BEGIN SELECT n AS first_value; SELECT n + 1 AS second_value; END')!
	defer { database.exec('DROP PROCEDURE v_db_stmt_multi') or {} }
	mut statement := database.prepare('CALL v_db_stmt_multi(?)')!
	defer { statement.close() or {} }
	first := statement.exec_one(['17'])!
	assert first.get_string('first_value') == '17'
	database.exec('SET @v_db_stmt_reset = 1')!
	second := statement.exec_one(['41'])!
	assert second.get_string('first_value') == '41'
	assert database.exec_one('SELECT @v_db_stmt_reset IS NULL')!.val(0) == '1'
	if _ := statement.exec([]) {
		assert false, 'missing parameters must not reuse a previous binding'
	}
	assert statement.exec_one(['5'])!.val(0) == '5'
	assert database.stats().open_connections == 1
}

fn test_mysql_driver_preserves_null_flags() {
	legacy := mysql.Row{['x']}
	assert legacy.val(0) == 'x'
	mut vals := []?string{}
	vals << none
	vals << ''
	source := mysql.NullableRow{ vals: vals }
	row := nullable_from_options(DriverRow{source.values(), ['missing', 'present']}, source.vals)
	assert row.val_opt(0) == none
	assert row.val_opt(1)? == ''
}
