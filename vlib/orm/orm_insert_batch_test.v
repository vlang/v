// vtest build: !sanitize-memory-clang
import db.sqlite
import orm

// InsertCountLog records what the ORM sent through CountingInsertConnection.
struct InsertCountLog {
mut:
	begins     int
	commits    int
	rollbacks  int
	tables     []string
	batch_rows []int
	fail_table string
	fail_after int
	failures   int
}

// CountingInsertConnection embeds the real adapter, so counting does not
// replace query execution with a stub.
struct CountingInsertConnection {
	sqlite.DB
mut:
	log &InsertCountLog
}

fn (mut db CountingInsertConnection) insert(table orm.Table, data orm.QueryData) ! {
	if table.name == db.log.fail_table {
		if db.log.failures >= db.log.fail_after {
			db.log.failures++
			return error('injected insert failure')
		}
		db.log.failures++
	}
	db.log.tables << table.name
	db.log.batch_rows << data.batch_rows
	return db.DB.insert(table, data)
}

fn (mut db CountingInsertConnection) orm_begin() ! {
	db.log.begins++
	db.DB.orm_begin()!
}

fn (mut db CountingInsertConnection) orm_commit() ! {
	db.log.commits++
	db.DB.orm_commit()!
}

fn (mut db CountingInsertConnection) orm_rollback() ! {
	db.log.rollbacks++
	db.DB.orm_rollback()!
}

@[table: 'orm_insert_batch_parents']
struct InsertBatchParent {
	id       int @[primary; sql: serial]
	name     string
	children []InsertBatchChild  @[fkey: 'parent_id']
	notes    ?[]InsertBatchChild @[fkey: 'parent_id']
}

@[table: 'orm_insert_batch_children']
struct InsertBatchChild {
	id        int @[primary]
	parent_id int
	name      string
}

@[table: 'orm_insert_rollback_parents']
struct InsertRollbackParent {
	id       int @[primary; sql: serial]
	name     string
	children []InsertRollbackChild @[fkey: 'parent_id']
}

@[table: 'orm_insert_rollback_children']
struct InsertRollbackChild {
	id        int @[primary; sql: serial]
	parent_id int
	name      string
}

fn test_parent_and_children_insert_share_one_transaction_and_batch_children() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table InsertBatchParent
		create table InsertBatchChild
	}!
	mut log := &InsertCountLog{}
	mut counted := CountingInsertConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[InsertBatchParent](counted)
	parents.insert(InsertBatchParent{
		name:     'parent'
		children: [
			InsertBatchChild{
				id:   1
				name: 'one'
			},
			InsertBatchChild{
				id:   2
				name: 'two'
			},
			InsertBatchChild{
				id:   3
				name: 'three'
			},
		]
		notes:    [
			InsertBatchChild{
				id:   4
				name: 'note one'
			},
			InsertBatchChild{
				id:   5
				name: 'note two'
			},
		]
	})!
	assert log.begins == 1
	assert log.commits == 1
	assert log.rollbacks == 0
	assert log.tables == ['orm_insert_batch_parents', 'orm_insert_batch_children',
		'orm_insert_batch_children']
	assert log.batch_rows == [0, 3, 2]
	parents_rows := sql db {
		select from InsertBatchParent
	}!
	assert parents_rows.len == 1
	children := sql db {
		select from InsertBatchChild where parent_id == parents_rows[0].id
	}!
	assert children.len == 5
}

fn test_serial_child_inserts_fall_back_to_one_insert_per_child() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table InsertRollbackParent
		create table InsertRollbackChild
	}!
	mut log := &InsertCountLog{}
	mut counted := CountingInsertConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[InsertRollbackParent](counted)
	parents.insert(InsertRollbackParent{
		name:     'parent'
		children: [
			InsertRollbackChild{
				name: 'first'
			},
			InsertRollbackChild{
				name: 'second'
			},
		]
	})!
	assert log.begins == 1
	assert log.commits == 1
	assert log.rollbacks == 0
	assert log.tables == ['orm_insert_rollback_parents', 'orm_insert_rollback_children',
		'orm_insert_rollback_children']
	children := sql db {
		select from InsertRollbackChild
	}!
	assert children.len == 2
	assert children[0].parent_id == 1
	assert children[1].parent_id == 1
}

fn test_failed_child_insert_rolls_back_parent() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table InsertRollbackParent
		create table InsertRollbackChild
	}!
	mut log := &InsertCountLog{
		fail_table: 'orm_insert_rollback_children'
		fail_after: 1
	}
	mut counted := CountingInsertConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[InsertRollbackParent](counted)
	if _ := parents.insert(InsertRollbackParent{
		name:     'doomed'
		children: [
			InsertRollbackChild{
				name: 'first'
			},
			InsertRollbackChild{
				name: 'second'
			},
		]
	})
	{
		assert false, 'expected the second child insert to fail'
	} else {
		assert err.msg() == 'injected insert failure'
	}
	assert log.begins == 1
	assert log.commits == 0
	assert log.rollbacks == 1
	assert sql db {
		select count from InsertRollbackParent
	}! == 0
	assert sql db {
		select count from InsertRollbackChild
	}! == 0
}

fn insert_batch_parent_in_tx(mut tx orm.Tx) !int {
	mut parents := orm.new_query[InsertBatchParent](tx)
	parents.insert(InsertBatchParent{
		name:     'tx parent'
		children: [
			InsertBatchChild{
				id:   10
				name: 'tx child one'
			},
			InsertBatchChild{
				id:   11
				name: 'tx child two'
			},
		]
	})!
	return 0
}

fn test_insert_inside_existing_transaction_does_not_begin_another() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table InsertBatchParent
		create table InsertBatchChild
	}!
	mut log := &InsertCountLog{}
	mut counted := CountingInsertConnection{
		DB:  db
		log: log
	}
	orm.transaction[int](mut counted, insert_batch_parent_in_tx)!
	assert log.begins == 1
	assert log.commits == 1
	assert log.rollbacks == 0
	assert sql db {
		select count from InsertBatchParent
	}! == 1
	assert sql db {
		select count from InsertBatchChild
	}! == 2
}

@[table: 'orm_insert_user_tx_notes']
struct InsertUserTxNote {
	id       int @[primary; sql: serial]
	text     string
	children []InsertUserTxChild @[fkey: 'note_id']
}

@[table: 'orm_insert_user_tx_children']
struct InsertUserTxChild {
	id      int @[primary; sql: serial]
	note_id int
	text    string
}

fn test_insert_inside_user_opened_transaction_does_not_nest_and_rolls_back() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table InsertUserTxNote
		create table InsertUserTxChild
	}!
	mut log := &InsertCountLog{}
	mut counted := CountingInsertConnection{
		DB:  db
		log: log
	}
	db.begin()!
	mut notes := orm.new_query[InsertUserTxNote](counted)
	notes.insert(InsertUserTxNote{
		text:     'a'
		children: [InsertUserTxChild{
			text: 'child'
		}]
	})!
	assert log.begins == 0
	assert log.commits == 0
	db.rollback()!
	assert sql db {
		select count from InsertUserTxNote
	}! == 0
	assert sql db {
		select count from InsertUserTxChild
	}! == 0
}

fn test_insert_after_raw_begin_does_not_nest_and_rolls_back() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table InsertUserTxNote
	}!
	db.exec('BEGIN')!
	mut notes := orm.new_query[InsertUserTxNote](db)
	notes.insert(InsertUserTxNote{
		text: 'a'
	})!
	db.exec('ROLLBACK')!
	assert sql db {
		select count from InsertUserTxNote
	}! == 0
}
