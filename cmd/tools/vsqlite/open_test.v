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
