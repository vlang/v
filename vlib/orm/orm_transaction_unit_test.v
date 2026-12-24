module orm

@[heap]
struct TxFakeConn {
mut:
	events       []string
	begin_err    bool
	commit_err   bool
	rollback_err bool
	release_err  bool
	last_where   QueryData
}

fn (mut c TxFakeConn) select(config SelectConfig, data QueryData, where QueryData) ![][]Primitive {
	c.events << 'select'
	c.last_where = where
	return [][]Primitive{}
}

fn (mut c TxFakeConn) insert(table Table, data QueryData) ! {
	c.events << 'insert'
}

fn (mut c TxFakeConn) update(table Table, data QueryData, where QueryData) ! {
	c.events << 'update'
	c.last_where = where
}

fn (mut c TxFakeConn) delete(table Table, where QueryData) ! {
	c.events << 'delete'
	c.last_where = where
}

fn (mut c TxFakeConn) create(table Table, fields []TableField) ! {
	c.events << 'create'
}

fn (mut c TxFakeConn) drop(table Table) ! {
	c.events << 'drop'
}

fn (mut c TxFakeConn) last_id() int {
	return 99
}

fn (mut c TxFakeConn) execute(query string) ![]Row {
	c.events << 'execute'
	return []Row{}
}

fn (mut c TxFakeConn) orm_begin() ! {
	c.events << 'begin'
	if c.begin_err {
		return error('begin failed')
	}
}

fn (mut c TxFakeConn) orm_commit() ! {
	c.events << 'commit'
	if c.commit_err {
		return error('commit failed')
	}
}

fn (mut c TxFakeConn) orm_rollback() ! {
	c.events << 'rollback'
	if c.rollback_err {
		return error('rollback failed')
	}
}

fn (mut c TxFakeConn) orm_savepoint(name string) ! {
	c.events << 'savepoint:${name}'
}

fn (mut c TxFakeConn) orm_rollback_to(name string) ! {
	c.events << 'rollback_to:${name}'
}

fn (mut c TxFakeConn) orm_release_savepoint(name string) ! {
	c.events << 'release:${name}'
	if c.release_err {
		return error('release failed')
	}
}

@[heap]
struct BareConn {
mut:
	inserts int
}

fn (mut c BareConn) select(config SelectConfig, data QueryData, where QueryData) ![][]Primitive {
	return [][]Primitive{}
}

fn (mut c BareConn) insert(table Table, data QueryData) ! {
	c.inserts++
}

fn (mut c BareConn) update(table Table, data QueryData, where QueryData) ! {}

fn (mut c BareConn) delete(table Table, where QueryData) ! {}

fn (mut c BareConn) create(table Table, fields []TableField) ! {}

fn (mut c BareConn) drop(table Table) ! {}

fn (mut c BareConn) last_id() int {
	return 0
}

fn (mut c BareConn) execute(query string) ![]Row {
	return []Row{}
}

fn test_begin_commit_and_inactive_errors() {
	mut conn := &TxFakeConn{}
	mut tx := begin(mut conn)!
	assert tx.is_active()
	tx.commit()!
	assert conn.events == ['begin', 'commit']
	assert !tx.is_active()
	tx.commit() or {
		assert err.msg() == 'transaction is inactive; cannot commit'
		return
	}
	assert false, 'a committed transaction must be inactive'
}

fn test_begin_rollback() {
	mut conn := &TxFakeConn{}
	mut tx := begin(mut conn)!
	tx.rollback()!
	assert conn.events == ['begin', 'rollback']
	assert !tx.is_active()
}

fn test_begin_error_is_returned() {
	mut conn := &TxFakeConn{
		begin_err: true
	}
	if _ := begin(mut conn) {
		assert false, 'begin errors must be returned'
	} else {
		assert err.msg() == 'begin failed'
	}
	assert conn.events == ['begin']
}

fn test_transaction_commits_on_success() {
	mut conn := &TxFakeConn{}
	result := transaction[int](mut conn, fn (mut tx Tx) !int {
		return 7
	})!
	assert result == 7
	assert conn.events == ['begin', 'commit']
}

fn test_transaction_rolls_back_on_callback_error() {
	mut conn := &TxFakeConn{}
	if _ := transaction[int](mut conn, fn (mut tx Tx) !int {
		return error('callback failed')
	}) {
		assert false, 'callback errors must be returned'
	} else {
		assert err.msg() == 'callback failed'
	}
	assert conn.events == ['begin', 'rollback']
}

fn test_transaction_reports_rollback_failure() {
	mut conn := &TxFakeConn{
		rollback_err: true
	}
	transaction[int](mut conn, fn (mut tx Tx) !int {
		return error('callback failed')
	}) or {
		assert err.msg() == 'transaction callback failed: callback failed; rollback failed: rollback failed'
		return
	}
	assert false, 'the rollback failure must be reported'
}

fn test_transaction_rolls_back_after_failed_commit() {
	mut conn := &TxFakeConn{
		commit_err: true
	}
	transaction[int](mut conn, fn (mut tx Tx) !int {
		return 1
	}) or {
		assert err.msg() == 'commit failed'
		assert conn.events == ['begin', 'commit', 'rollback']
		return
	}
	assert false, 'the commit error must be returned'
}

fn test_transaction_reports_commit_and_rollback_failure() {
	mut conn := &TxFakeConn{
		commit_err:   true
		rollback_err: true
	}
	transaction[int](mut conn, fn (mut tx Tx) !int {
		return 1
	}) or {
		assert err.msg() == 'transaction commit failed: commit failed; rollback failed: rollback failed'
		return
	}
	assert false, 'both errors must be reported'
}

fn test_transaction_rejects_callback_that_closes_it() {
	mut conn := &TxFakeConn{}
	if _ := transaction[int](mut conn, fn (mut tx Tx) !int {
		tx.commit()!
		return 1
	}) {
		assert false, 'closing the transaction in the callback must fail'
	} else {
		assert err.msg() == 'transaction callback must not close the transaction explicitly'
	}
}

fn test_manual_savepoints() {
	mut conn := &TxFakeConn{}
	mut tx := begin(mut conn)!
	mut sp := tx.savepoint()!
	assert sp.inner.name == 'v_orm_sp_1'
	sp.release()!
	assert conn.events == ['begin', 'savepoint:v_orm_sp_1', 'release:v_orm_sp_1']
	mut sp2 := tx.savepoint()!
	assert sp2.inner.name == 'v_orm_sp_2'
	sp2.rollback()!
	assert conn.events == ['begin', 'savepoint:v_orm_sp_1', 'release:v_orm_sp_1', 'savepoint:v_orm_sp_2',
		'rollback_to:v_orm_sp_2', 'release:v_orm_sp_2']
	tx.commit()!
}

fn test_nested_transaction_commits_and_rolls_back_savepoints() {
	mut conn := &TxFakeConn{}
	transaction[int](mut conn, fn (mut tx Tx) !int {
		nested := tx.transaction[int](fn (mut nested Tx) !int {
			return 3
		})!
		return nested
	})!
	assert conn.events == ['begin', 'savepoint:v_orm_sp_1', 'release:v_orm_sp_1', 'commit']

	mut failing := &TxFakeConn{}
	transaction[int](mut failing, fn (mut tx Tx) !int {
		tx.transaction[int](fn (mut nested Tx) !int {
			return error('nested failed')
		}) or {}
		return 0
	})!
	assert failing.events == ['begin', 'savepoint:v_orm_sp_1', 'rollback_to:v_orm_sp_1',
		'release:v_orm_sp_1', 'commit']
}

fn test_nested_transaction_reports_release_failure() {
	mut conn := &TxFakeConn{
		release_err: true
	}
	transaction[int](mut conn, fn (mut tx Tx) !int {
		tx.transaction[int](fn (mut nested Tx) !int {
			return 1
		}) or {}
		return 0
	})!
	assert conn.events == ['begin', 'savepoint:v_orm_sp_1', 'release:v_orm_sp_1',
		'rollback_to:v_orm_sp_1', 'release:v_orm_sp_1', 'commit']
}

fn test_savepoint_inactive_errors() {
	mut conn := &TxFakeConn{}
	mut tx := begin(mut conn)!
	mut sp := tx.savepoint()!
	sp.release()!
	sp.release() or {
		assert err.msg() == 'savepoint is inactive; cannot release'
		tx.rollback()!
		return
	}
	assert false, 'a released savepoint must be inactive'
}

fn test_savepoint_becomes_inactive_with_parent() {
	mut conn := &TxFakeConn{}
	mut tx := begin(mut conn)!
	mut sp := tx.savepoint()!
	tx.commit()!
	sp.rollback() or {
		assert err.msg() == 'savepoint is inactive; cannot rollback'
		return
	}
	assert false, 'the savepoint must follow its parent transaction'
}

fn test_uninitialized_tx_and_savepoint() {
	mut tx := Tx{}
	assert !tx.is_active()
	mut commit_failed := false
	tx.commit() or {
		commit_failed = true
		assert err.msg() == 'transaction is not initialized'
	}
	assert commit_failed
	if _ := tx.savepoint() {
		assert false, 'an uninitialized transaction must not create savepoints'
	} else {
		assert err.msg() == 'transaction is not initialized'
	}
	assert tx.last_id() == 0
	mut sp := Savepoint{}
	mut release_failed := false
	sp.release() or {
		release_failed = true
		assert err.msg() == 'savepoint is not initialized'
	}
	assert release_failed
}

fn test_tx_forwards_connection_methods() {
	mut conn := &TxFakeConn{}
	mut tx := begin(mut conn)!
	tx.select(SelectConfig{
		table: new_table('items', [])
	}, QueryData{}, QueryData{
		fields: ['id']
	})!
	tx.insert(new_table('items', []), QueryData{})!
	tx.update(new_table('items', []), QueryData{}, QueryData{})!
	tx.delete(new_table('items', []), QueryData{})!
	tx.create(new_table('items', []), [])!
	tx.drop(new_table('items', []))!
	assert tx.last_id() == 99
	tx.execute('SELECT 1')!
	assert conn.events == ['begin', 'select', 'insert', 'update', 'delete', 'create', 'drop', 'execute']
	tx.commit()!
	tx.execute('SELECT 1') or {
		assert err.msg() == 'transaction is inactive; cannot use the transaction'
		return
	}
	assert false, 'a committed transaction must not execute'
}

fn test_db_forwards_transaction_methods() {
	mut conn := &TxFakeConn{}
	mut db := new_db(conn, DataScope{})
	db.orm_begin()!
	db.orm_savepoint('sp')!
	db.orm_rollback_to('sp')!
	db.orm_release_savepoint('sp')!
	db.orm_commit()!
	db.orm_begin()!
	db.orm_rollback()!
	assert conn.events == ['begin', 'savepoint:sp', 'rollback_to:sp', 'release:sp', 'commit', 'begin',
		'rollback']
}

fn test_db_reports_missing_transaction_support() {
	mut conn := &BareConn{}
	mut db := new_db(conn, DataScope{})
	db.orm_begin() or {
		assert err.msg() == 'orm.DB: underlying connection does not support transactions'
		return
	}
	assert false, 'a non transactional connection must be rejected'
}
