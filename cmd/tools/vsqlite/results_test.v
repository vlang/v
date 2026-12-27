module main

import db.sqlite
import os

fn test_commented_query_in_script() ! {
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	path := os.join_path(os.vtmp_dir(), 'vsqlite-query-${os.getpid()}.sql')
	os.write_file(path, '-- users\n/* list */ SELECT 42 AS id;')!
	defer { os.rm(path) or {} }
	app.exec_file(path)
	assert app.last_rows.len == 1
	assert app.last_rows[0].vals == ['42']
}

fn test_empty_query_clears_export_rows() ! {
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	assert app.run('select 1 as a')
	assert app.last_rows.len == 1
	assert app.run('create table t (x)')
	assert app.run('insert into t values (1)')
	assert app.last_rows[0].vals == ['1']
	assert app.run('select 2 as b where 0')
	assert app.last_rows.len == 0
}

fn test_returning_results() ! {
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	sqlite_version_parts := app.db.exec_one('select sqlite_version()')!.vals[0].split('.')
	if sqlite_version_parts[0].int() == 3 && sqlite_version_parts[1].int() < 35 {
		return
	}
	app.db.exec('create table t (x integer)')!
	assert app.run('insert into t values (1), (2) returning x')
	assert app.last_rows.len == 2
	assert app.run('update t set x = 3 where x = 2 returning x')
	assert app.last_rows[0].vals == ['3']
	assert app.run('delete from t where x = 1 returning x')
	assert app.last_rows[0].vals == ['1']
	assert app.run('delete from t where x = 1 returning x')
	assert app.last_rows.len == 0
}

fn test_insert_counts() ! {
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	app.db.exec('create table t (x integer unique)')!
	flush_stdout()
	mut capture := os.stdio_capture()!
	app.run('insert into t values (1), (2), (3)')
	app.run('insert or ignore into t values (1)')
	app.run('insert into t values (4)')
	flush_stdout()
	lines, _ := capture.finish()
	output := lines.join('\n')
	assert output.contains('Inserted 3 rows')
	assert output.contains('Inserted 0 rows')
	assert output.contains('Inserted 1 row (rowid: 4)')
}

fn test_empty_json_is_an_array() ! {
	path := os.join_path(os.vtmp_dir(), 'vsqlite-empty-${os.getpid()}.json')
	mut app := App{ db: sqlite.connect(':memory:')!, mode: .json, output_path: path, output_once: true }
	defer {
		app.db.close() or {}
		os.rm(path) or {}
	}
	assert app.run('select 1 where 0')
	assert os.read_file(path)!.trim_space() == '[]'
	assert app.output_path == ''
}

fn test_json_output_is_only_the_array() ! {
	path := os.join_path(os.vtmp_dir(), 'vsqlite-one-${os.getpid()}.json')
	mut app := App{ db: sqlite.connect(':memory:')!, mode: .json, output_path: path }
	defer {
		app.db.close() or {}
		os.rm(path) or {}
	}
	assert app.run('select 1 as a')
	output := os.read_file(path)!.trim_space()
	assert output == '[{"a":"1"}]'
}
