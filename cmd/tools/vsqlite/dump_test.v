module main

import db.sqlite

fn test_dump_restores_references_views_and_user_tables() {
	mut src := sqlite.connect(':memory:')!
	defer { src.close() or {} }
	for stmt in [
		'create table z_parent(id integer primary key)',
		'create table a_child(p references z_parent(id))',
		'insert into z_parent values(1)',
		'insert into a_child values(1)',
		'create table sqlitedata(x)',
		'create view v_users as select * from z_parent',
		'create trigger a_trig instead of insert on v_users begin insert into sqlitedata values(new.id); end',
	] {
		src.exec(stmt)!
	}
	assert 'sqlitedata' in src.tables()!
	mut dst := sqlite.connect(':memory:')!
	defer { dst.close() or {} }
	dst.exec('pragma foreign_keys=on')!
	for stmt in split_statements(dump_database(mut src)) { dst.exec(stmt)! }
	assert dst.exec('pragma foreign_keys')![0].vals == ['1']
	assert dst.exec('pragma foreign_key_check')!.len == 0
	assert dst.exec('select p from a_child')![0].vals == ['1']
	dst.exec('insert into v_users values (2)')!
	assert dst.exec('select x from sqlitedata')![0].vals == ['2']
}

fn test_dump_preserves_autoincrement_counters() {
	mut src := sqlite.connect(':memory:')!
	defer { src.close() or {} }
	src.exec('create table t(id integer primary key autoincrement)')!
	src.exec('insert into t values(1), (2), (3)')!
	src.exec('delete from t where id = 3')!
	src.exec('create table "a\'b"(id integer primary key autoincrement)')!
	src.exec('insert into "a\'b" values(42)')!
	src.exec('delete from "a\'b"')!
	mut dst := sqlite.connect(':memory:')!
	defer { dst.close() or {} }
	for stmt in split_statements(dump_database(mut src)) {
		dst.exec(stmt)!
	}
	dst.exec('insert into t default values')!
	assert dst.q_int('select max(id) from t')! == 4
	dst.exec('insert into "a\'b" default values')!
	assert dst.q_int('select id from "a\'b"')! == 43
}
