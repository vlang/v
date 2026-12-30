// vtest build: db_mssql?
module db

import db.mssql
import os

fn test_mssql_driver_supports_prepared_statements() {
	// No live server is needed to check that the adapter satisfies the
	// interface; a zero Connection is never used for I/O here.
	mut concrete := MssqlDriver{
		conn: mssql.Connection{}
	}
	mut driver := Driver(concrete)
	assert driver is PrepareDriver, 'the built-in mssql driver must prepare statements'
}

fn test_mssql_result_to_rows_copies_column_names() {
	result := mssql.Result{
		names: ['name', 'status']
		rows:  [
			mssql.Row{
				vals: ['alice', 'active']
			},
		]
	}

	normalized := mssql_result_to_rows(result)
	assert normalized.len == 1
	assert normalized[0].names == ['name', 'status']
	assert normalized[0].val(0) == 'alice'
	assert normalized[0].get_string('name') == 'alice'
	assert normalized[0].get_string('status') == 'active'
}

fn test_mssql_prepared_stmt_zero_affected_rows_and_rebind() {
	$if !network ? {
		return
	}
	conn_str := os.getenv_opt('VMSSQL_CONN_STR') or { return }
	mut conn := mssql.open(conn_str)!
	defer { conn.close() }
	conn.query('create table [#v_db_stmt_counts] (name varchar(48))')!
	defer { conn.query('drop table [#v_db_stmt_counts]') or {} }
	mut insert_stmt := conn.prepare('insert into [#v_db_stmt_counts] (name) values (?)')!
	defer { insert_stmt.close() }
	insert_stmt.exec(['alpha'])!
	mut update_stmt := conn.prepare('update [#v_db_stmt_counts] set name = ? where name = ?')!
	defer { update_stmt.close() }
	assert update_stmt.exec(['beta', 'missing'])!.num_rows_affected == 0
	assert update_stmt.exec(['beta', 'alpha'])!.num_rows_affected == 1
	mut select_stmt := conn.prepare('select name from [#v_db_stmt_counts] where name = ?')!
	defer { select_stmt.close() }
	assert select_stmt.exec(['alpha'])!.rows.len == 0
	assert select_stmt.exec(['beta'])!.rows[0].val(0) == 'beta'
}

fn test_mssql_driver_preserves_null_flags() {
	source := mssql.Row{ vals: ['', ''], nulls: [true, false] }
	row := nullable_from_flags(mssql_row_to_row(source, ['missing', 'present']), source)
	assert row.val_opt(0) == none
	assert row.val_opt(1)? == ''
}
