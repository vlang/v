module main

import db.sqlite
import os

fn test_open_releases_previous_write_lock() {
	path := os.join_path(os.vtmp_dir(), 'sqlite_open_${os.getpid()}.db')
	defer { os.rm(path) or {} }
	mut app := App{ db: sqlite.connect(path)!, db_path: path }
	defer { app.db.close() or {} }
	app.db.exec('create table sample (n integer)')!
	app.db.exec('begin immediate')!
	app.dot_cmd('.open :memory:')
	assert app.db_path == ':memory:'
	mut writer := sqlite.connect(path)!
	defer { writer.close() or {} }
	writer.exec('insert into sample values (1)')!
}

fn test_lint_index_prefixes() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	db.exec('create table child (name, user_id, primary key (name,user_id))')!
	db.exec('create index ix on child(name,user_id)')!
	indexes := table_indexes(db, 'child')
	assert !index_covers(indexes, ['user_id'])
	assert index_covers(indexes, ['name'])
	assert index_covers(indexes, ['name', 'user_id'])
	assert index_covers(indexes, ['user_id', 'name'])
}

fn test_cli_preserves_journal_mode() {
	cwd := os.getwd()
	os.chdir(os.vtmp_dir())!
	defer { os.chdir(cwd) or { panic(err) } }
	path := 'sqlite_journal_${os.getpid()}.db'
	defer { os.rm(path) or {} }
	mut db := sqlite.connect(path)!
	db.exec('create table t(x)')!
	assert db.q_string('pragma journal_mode=delete')! == 'delete'
	db.close()!
	result := os.exec([@VEXE, '-no-prod-options', 'sqlite', path, 'select 1'])
	assert result.exit_code == 0, result.output
	mut app := App{ db: sqlite.connect(path)! }
	defer { app.db.close() or {} }
	assert app.db.q_string('pragma journal_mode')! == 'delete'
	app.dot_cmd('.open ${path}')
	assert app.db_path == path
	assert app.db.q_string('pragma journal_mode')! == 'delete'
	assert app.db.q_string('pragma foreign_keys')! == '1'
}
