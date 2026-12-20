module db

import orm
import os
import time

struct OrmAdapterItem {
	id   int @[primary; sql: serial]
	name string
	age  int
}

fn orm_adapter_db_path(tag string) string {
	return os.join_path(os.vtmp_dir(), 'db_orm_adapter_${tag}_${os.getpid()}_${time.now().unix_nano()}.db')
}

fn test_orm_conn_uses_one_pinned_connection() {
	path := orm_adapter_db_path('conn')
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: path },
		max_open_conns: 2
		max_idle_conns: 2
	)
	defer {
		database.close() or {}
		os.rm(path) or {}
	}
	mut conn := new_orm_conn(mut database)!
	assert database.stats().in_use == 1

	sql conn {
		create table OrmAdapterItem
	}!

	item := OrmAdapterItem{
		name: 'alice'
		age:  30
	}
	inserted_id := sql conn {
		insert item into OrmAdapterItem
	}!
	assert inserted_id == 1
	assert conn.last_id() == 1

	// A statement on another pooled connection must not change last_id().
	database.exec("insert into OrmAdapterItem (name, age) values ('bob', 40)")!
	assert conn.last_id() == 1

	// The adapter satisfies the ORM interfaces, not just the method set.
	mut as_connection := orm.Connection(conn)
	assert as_connection.last_id() == 1

	selected := sql conn {
		select from OrmAdapterItem where id == inserted_id
	}!
	assert selected.len == 1
	assert selected[0].name == 'alice'
	assert selected[0].age == 30

	sql conn {
		update OrmAdapterItem set name = 'alicia', age = 31 where id == inserted_id
	}!
	updated := sql conn {
		select from OrmAdapterItem where id == inserted_id
	}!
	assert updated.len == 1
	assert updated[0].name == 'alicia'
	assert updated[0].age == 31

	sql conn {
		delete from OrmAdapterItem where id == inserted_id
	}!
	remaining := sql conn {
		select from OrmAdapterItem
	}!
	assert remaining.len == 1
	assert remaining[0].name == 'bob'

	raw := conn.execute('select count(*) as n from OrmAdapterItem')!
	assert raw.len == 1
	assert raw[0].vals[0] == '1'

	sql conn {
		drop table OrmAdapterItem
	}!

	conn.close()!
	assert database.stats().in_use == 0
	// closing twice is harmless
	conn.close()!
	if _ := conn.execute('select 1') {
		assert false, 'a closed ORM connection must not run statements'
	} else {
		assert err.msg() == 'db: orm connection is closed'
	}
	assert conn.last_id() == 0
}

fn test_orm_tx_commit_rollback_and_savepoints() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
	)
	defer {
		database.close() or {}
	}
	database.exec('create table items (id integer primary key, name text)')!
	table := orm.Table{
		name: 'items'
	}

	mut tx := database.begin()!
	mut orm_tx := new_orm_tx(tx)!
	// The transaction already started, so orm_begin is a no-op.
	orm_tx.orm_begin()!
	orm_tx.insert(table, orm.QueryData{
		fields: ['name']
		data:   [orm.Primitive('alice')]
	})!
	assert orm_tx.last_id() == 1
	mut as_tx_connection := orm.TransactionalConnection(orm_tx)
	assert as_tx_connection.last_id() == 1

	orm_tx.orm_savepoint('sp')!
	orm_tx.insert(table, orm.QueryData{
		fields: ['name']
		data:   [orm.Primitive('bob')]
	})!
	assert orm_tx.last_id() == 2
	assert orm_tx.execute('select count(*) from items')![0].vals[0] == '2'
	orm_tx.orm_rollback_to('sp')!
	orm_tx.orm_release_savepoint('sp')!
	assert orm_tx.execute('select count(*) from items')![0].vals[0] == '1'

	orm_tx.orm_commit()!
	assert orm_tx.last_id() == 0
	// Rollback after commit does nothing.
	orm_tx.orm_rollback()!
	if _ := orm_tx.insert(table, orm.QueryData{
		fields: ['name']
		data:   [orm.Primitive('ignored')]
	})
	{
		assert false, 'a finished ORM transaction must not run statements'
	} else {
		assert err.msg() == 'db: transaction is already finished'
	}
	assert database.exec_one('select count(*) from items')!.val(0) == '1'

	mut tx2 := database.begin()!
	mut orm_tx2 := new_orm_tx(tx2)!
	orm_tx2.insert(table, orm.QueryData{
		fields: ['name']
		data:   [orm.Primitive('carol')]
	})!
	orm_tx2.orm_rollback()!
	assert database.exec_one('select count(*) from items')!.val(0) == '1'

	if _ := new_orm_tx(tx2) {
		assert false, 'wrapping a finished transaction must fail'
	} else {
		assert err.msg() == 'db: transaction is already finished'
	}
	assert database.stats().in_use == 0
}

struct OrmAdapterPlainFactory {}

fn (factory OrmAdapterPlainFactory) connect() !&Driver {
	return &OrmAdapterPlainDriver{}
}

struct OrmAdapterPlainDriver {}

fn (mut driver OrmAdapterPlainDriver) exec(_ string) ![]DriverRow {
	return []DriverRow{}
}

fn (mut driver OrmAdapterPlainDriver) exec_one(_ string) !DriverRow {
	return DriverRow{}
}

fn (mut driver OrmAdapterPlainDriver) exec_param_many(_ string, _ []string) ![]DriverRow {
	return []DriverRow{}
}

fn (mut driver OrmAdapterPlainDriver) validate() !bool {
	return true
}

fn (mut driver OrmAdapterPlainDriver) reset() ! {}

fn (mut driver OrmAdapterPlainDriver) close() ! {}

fn test_orm_conn_rejects_a_driver_without_orm_support() {
	mut database := new_db(OrmAdapterPlainFactory{}, max_open_conns: 1)
	defer {
		database.close() or {}
	}
	if _ := new_orm_conn(mut database) {
		assert false, 'a driver without ORM support must be rejected'
	} else {
		assert err.msg() == 'db: driver does not implement OrmDriver'
	}
	// The rejected connection was returned to the pool.
	mut conn := database.acquire()!
	conn.close()!
}
