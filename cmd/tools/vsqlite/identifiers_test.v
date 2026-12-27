module main

import db.sqlite
import os

fn test_csv_and_insert_identifier_quoting() {
	path := os.join_path(os.vtmp_dir(), 'sql_names_${os.getpid()}.csv')
	os.write_file(path, 'order,first name,"a""b"\n1,Alice,2\n')!
	defer { os.rm(path) or {} }
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	app.db.exec('CREATE TABLE "group" ("order","first name","a""b")')!
	app.import_csv(path, 'group')
	rows := app.db.exec('SELECT * FROM "group"')!
	assert rows.len == 1
	assert rows[0].vals == ['1', 'Alice', '2']
	statement := format_opts(rows, mode: .insert, table_name: 'group')
	app.db.exec(statement)!
	assert app.db.exec('SELECT * FROM "group"')!.len == 2
}

fn test_qualified_and_literal_dotted_table_names() {
	path := os.join_path(os.vtmp_dir(), 'sql_qualified_${os.getpid()}.csv')
	os.write_file(path, 'id\n1\n')!
	defer { os.rm(path) or {} }
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	for table in ['main.users', '"main.users"'] {
		app.db.exec('create table ${table} (id)')!
		app.import_csv(path, table)
		rows := app.db.exec('select * from ${table}')!
		assert rows.len == 1
		app.db.exec(format_opts(rows, mode: .insert, table_name: table))!
		assert app.db.exec('select * from ${table}')!.len == 2
	}
}
