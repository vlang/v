module main

import db.sqlite
import os

fn test_insert_mode_quotes_result_names() ! {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	rows := db.exec('SELECT 1 AS "order", count(*), 3 AS "a""b"')!
	db.exec('CREATE TABLE t2("order", "count(*)", "a""b")')!
	stmt := format_opts(rows, mode: .insert, table_name: 'main.t2')
	db.exec(stmt)!
	assert db.exec('SELECT * FROM t2')![0].vals == ['1', '1', '3']
}

fn test_import_quotes_headers_and_table() ! {
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	file := os.join_path(os.vtmp_dir(), 'vsqlite-${os.getpid()}.csv')
	os.write_file(file, 'id,order,first name,"a""b"\n1,2,Ada,3\n')!
	defer { os.rm(file) or {} }
	for table, target in {
		't':     't'
		'order': 'main.order'
		'group': '"main".group'
		'x.y':   'main."x.y"'
		'a.b':   '"a.b"'
	} {
		app.db.exec('CREATE TABLE "${table}"(id, "order", "first name", "a""b")')!
		app.import_csv(file, target)
		rows := app.db.exec('SELECT * FROM "${table}"')!
		assert rows.len == 1
		assert rows[0].vals == ['1', '2', 'Ada', '3']
	}
}
