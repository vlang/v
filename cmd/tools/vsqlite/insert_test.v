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

fn test_failed_import_ends_transaction_while_another_connection_reads() ! {
	base := os.join_path(os.vtmp_dir(), 'vsqlite-locked-${os.getpid()}')
	db_file := '${base}.db'
	csv_file := '${base}.csv'
	defer {
		for file in [db_file, '${db_file}-journal', csv_file] {
			os.rm(file) or {}
		}
	}
	mut app := App{
		db: sqlite.connect(db_file)!
	}
	defer { app.db.close() or {} }
	mut reader := sqlite.connect(db_file)!
	defer { reader.close() or {} }
	app.db.busy_timeout(0)
	reader.busy_timeout(0)
	app.db.exec('CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT NOT NULL)')!

	for i, csv in [
		'id,name\n10,Ada\n10,Duplicate\n', // fails on a row
		'id,name\n10,Ada\n11,Grace\n', // fails on the final release
	] {
		os.write_file(csv_file, csv)!
		reader.exec('BEGIN')!
		reader.exec('SELECT * FROM t')!
		assert !app.import_csv(csv_file, 't')
		reader.exec('COMMIT')!

		assert !app.db.orm_in_transaction()
		// Later changes are committed at once, and the other connection can write too.
		app.db.exec("INSERT INTO t VALUES (${2 * i}, 'after')")!
		reader.exec("INSERT INTO t VALUES (${2 * i + 1}, 'other')")!
		assert reader.exec('SELECT id FROM t ORDER BY id')!.map(it.vals[0]) == []string{len: 2 * i + 2, init: index.str()}
	}
}

fn test_failed_import_keeps_user_savepoint_of_the_same_name() ! {
	mut app := App{
		db: sqlite.connect(':memory:')!
	}
	defer { app.db.close() or {} }
	app.db.exec('CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT NOT NULL)')!
	csv_file := os.join_path(os.vtmp_dir(), 'vsqlite-same-name-${os.getpid()}.csv')
	os.write_file(csv_file, 'id,name\n2,Ada\n2,Duplicate\n')!
	defer { os.rm(csv_file) or {} }

	app.db.exec('SAVEPOINT ${import_savepoint}')!
	app.db.exec("INSERT INTO t VALUES (1, 'user')")!
	assert !app.import_csv(csv_file, 't')
	assert app.db.orm_in_transaction()
	app.db.exec('RELEASE SAVEPOINT ${import_savepoint}')!
	assert !app.db.orm_in_transaction()
	assert app.db.exec('SELECT id, name FROM t')!.map(it.vals) == [['1', 'user']]
}

fn test_import_row_that_rolls_back_the_user_transaction() ! {
	mut app := App{
		db: sqlite.connect(':memory:')!
	}
	defer { app.db.close() or {} }
	app.db.exec('CREATE TABLE t(id INTEGER PRIMARY KEY, name TEXT NOT NULL)')!
	app.db.exec("CREATE TRIGGER no_bad BEFORE INSERT ON t WHEN new.name = 'bad' BEGIN SELECT RAISE(ROLLBACK, 'bad name'); END")!
	csv_file := os.join_path(os.vtmp_dir(), 'vsqlite-raise-${os.getpid()}.csv')
	os.write_file(csv_file, 'id,name\n2,Ada\n3,bad\n4,Grace\n')!
	defer { os.rm(csv_file) or {} }

	for begin in ['', 'BEGIN'] {
		app.db.exec(begin)!
		assert !app.import_csv(csv_file, 't')
		assert !app.db.orm_in_transaction()
		assert app.db.exec('SELECT id FROM t')!.len == 0
	}
}
