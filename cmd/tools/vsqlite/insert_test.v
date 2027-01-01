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

fn test_import_savepoint_outside_transaction() ! {
	mut app := App{
		db: sqlite.connect(':memory:')!
	}
	defer { app.db.close() or {} }
	app.db.exec('CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT NOT NULL)')!

	good_file := os.join_path(os.vtmp_dir(), 'vsqlite-good-outside-${os.getpid()}.csv')
	os.write_file(good_file, 'id,name\n1,Ada\n2,Grace\n')!
	defer { os.rm(good_file) or {} }
	assert app.import_csv(good_file, 't')
	assert app.db.exec('SELECT id, name FROM t ORDER BY id')!.map(it.vals) == [
		['1', 'Ada'],
		['2', 'Grace'],
	]
	// The savepoint committed and left no open transaction.
	app.db.exec('BEGIN')!
	app.db.exec('ROLLBACK')!

	bad_file := os.join_path(os.vtmp_dir(), 'vsqlite-bad-outside-${os.getpid()}.csv')
	os.write_file(bad_file, 'id,name\n3,Linus\n1,Duplicate\n')!
	defer { os.rm(bad_file) or {} }
	assert !app.import_csv(bad_file, 't')
	assert app.db.exec('SELECT id, name FROM t ORDER BY id')!.map(it.vals) == [
		['1', 'Ada'],
		['2', 'Grace'],
	]
	// Failed import rolled back and released the savepoint, leaving no open transaction.
	app.db.exec('BEGIN')!
	app.db.exec('ROLLBACK')!
}

fn test_import_savepoint_inside_transaction_failure() ! {
	mut app := App{
		db: sqlite.connect(':memory:')!
	}
	defer { app.db.close() or {} }
	app.db.exec('CREATE TABLE other(x INTEGER)')!
	app.db.exec('CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT NOT NULL)')!

	bad_file := os.join_path(os.vtmp_dir(), 'vsqlite-bad-inside-${os.getpid()}.csv')
	os.write_file(bad_file, 'id,name\n1,Ada\n1,Duplicate\n')!
	defer { os.rm(bad_file) or {} }

	app.db.exec('BEGIN')!
	app.db.exec('INSERT INTO other VALUES (1)')!
	assert !app.import_csv(bad_file, 't')
	app.db.exec('COMMIT')!

	assert app.db.exec('SELECT x FROM other')!.map(it.vals) == [['1']]
	assert app.db.exec('SELECT id, name FROM t')!.len == 0
}

fn test_import_savepoint_inside_transaction_success() ! {
	mut app := App{
		db: sqlite.connect(':memory:')!
	}
	defer { app.db.close() or {} }
	app.db.exec('CREATE TABLE other(x INTEGER)')!
	app.db.exec('CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT NOT NULL)')!

	good_file := os.join_path(os.vtmp_dir(), 'vsqlite-good-inside-${os.getpid()}.csv')
	os.write_file(good_file, 'id,name\n1,Ada\n2,Grace\n')!
	defer { os.rm(good_file) or {} }

	app.db.exec('BEGIN')!
	app.db.exec('INSERT INTO other VALUES (1)')!
	assert app.import_csv(good_file, 't')
	app.db.exec('ROLLBACK')!

	assert app.db.exec('SELECT x FROM other')!.len == 0
	assert app.db.exec('SELECT id, name FROM t')!.len == 0

	app.db.exec('BEGIN')!
	app.db.exec('INSERT INTO other VALUES (2)')!
	assert app.import_csv(good_file, 't')
	app.db.exec('COMMIT')!

	assert app.db.exec('SELECT x FROM other')!.map(it.vals) == [['2']]
	assert app.db.exec('SELECT id, name FROM t ORDER BY id')!.map(it.vals) == [
		['1', 'Ada'],
		['2', 'Grace'],
	]
}
