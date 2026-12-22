module db

import orm
import sync

// OrmDriver is implemented by a Driver whose physical connection can run ORM
// statements. orm_connection must return an ORM connection bound to the same
// physical connection as the driver, so that ORM statements and last_id()
// observe one session.
pub interface OrmDriver {
	Driver
mut:
	orm_connection() orm.Connection
}

// orm_connection returns the SQLite connection behind this driver.
fn (mut driver SqliteDriver) orm_connection() orm.Connection {
	return driver.conn
}

// OrmConn is a pinned unit-of-work ORM connection. It checks out one
// connection from a DB's pool when it is created and keeps it until close, so
// every ORM statement - including the last_id() call that follows an INSERT -
// runs on the same physical connection.
//
// An OrmConn is not a transaction. Begin one on the pool with DB.begin() and
// wrap it with new_orm_tx when transaction primitives are needed.
@[heap]
pub struct OrmConn {
mut:
	state &OrmConnState
}

@[heap]
struct OrmConnState {
mut:
	mu       &sync.Mutex = sync.new_mutex()
	conn     &Conn       = unsafe { nil }
	orm_conn orm.Connection
	closed   bool
}

fn (state &OrmConnState) ensure_active() ! {
	if state.closed || isnil(state.conn) {
		return error('db: orm connection is closed')
	}
}

// new_orm_conn checks out one connection from database and returns an ORM
// connection bound to it. Call close when the unit of work is done.
// The driver must implement OrmDriver.
pub fn new_orm_conn(mut database DB) !&OrmConn {
	mut conn := database.acquire()!
	orm_conn := conn.orm_connection() or {
		conn.close() or {}
		return err
	}
	return &OrmConn{
		state: &OrmConnState{
			conn:     conn
			orm_conn: orm_conn
		}
	}
}

// orm_connection resolves the ORM connection behind a checked-out handle.
fn (mut c Conn) orm_connection() !orm.Connection {
	c.state.mu.lock()
	defer { c.state.mu.unlock() }
	c.ensure_active()!
	if mut c.state.driver is OrmDriver {
		return c.state.driver.orm_connection()
	}
	return error('db: driver does not implement OrmDriver')
}

// select runs an ORM SELECT on the pinned connection.
pub fn (mut o OrmConn) select(config orm.SelectConfig, data orm.QueryData, where orm.QueryData) ![][]orm.Primitive {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	return orm_conn.select(config, data, where)
}

// select_plan runs a full SQL plan on the pinned connection when it supports
// orm.PlanConnection; otherwise it returns an explicit error.
pub fn (mut o OrmConn) select_plan(config orm.SelectConfig, plan &orm.SqlQuery) ![][]orm.Primitive {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	if orm_conn is orm.PlanConnection {
		mut plan_conn := orm_conn as orm.PlanConnection
		return plan_conn.select_plan(config, plan)
	}
	return error('db: the pinned ORM connection does not support full SQL plans')
}

// insert runs an ORM INSERT on the pinned connection.
pub fn (mut o OrmConn) insert(table orm.Table, data orm.QueryData) ! {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.insert(table, data)!
}

// update runs an ORM UPDATE on the pinned connection.
pub fn (mut o OrmConn) update(table orm.Table, data orm.QueryData, where orm.QueryData) ! {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.update(table, data, where)!
}

// delete runs an ORM DELETE on the pinned connection.
pub fn (mut o OrmConn) delete(table orm.Table, where orm.QueryData) ! {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.delete(table, where)!
}

// create runs ORM table creation on the pinned connection.
pub fn (mut o OrmConn) create(table orm.Table, fields []orm.TableField) ! {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.create(table, fields)!
}

// drop runs ORM table destruction on the pinned connection.
pub fn (mut o OrmConn) drop(table orm.Table) ! {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.drop(table)!
}

// last_id returns the last inserted id of the pinned connection, so it always
// describes an INSERT made through this OrmConn. It returns 0 after close.
pub fn (mut o OrmConn) last_id() int {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	if state.closed || isnil(state.conn) {
		return 0
	}
	mut orm_conn := state.orm_conn
	return orm_conn.last_id()
}

// execute runs a raw SQL query on the pinned connection.
pub fn (mut o OrmConn) execute(query string) ![]orm.Row {
	mut state := o.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.ensure_active()!
	mut orm_conn := state.orm_conn
	return orm_conn.execute(query)
}

// close releases the pinned connection back to its pool. Later statements
// fail and last_id returns 0; closing twice is harmless.
pub fn (mut o OrmConn) close() ! {
	mut state := o.state
	state.mu.lock()
	if state.closed {
		state.mu.unlock()
		return
	}
	state.closed = true
	mut conn := state.conn
	state.conn = unsafe { nil }
	state.mu.unlock()
	conn.close()!
}

// OrmTx runs ORM statements inside a db.Tx. Every statement uses the
// transaction's pinned connection, so last_id() observes the same connection
// as the preceding INSERT. It implements orm.TransactionalConnection.
//
// Begin the transaction with DB.begin() before creating the adapter. The
// orm_begin method is a no-op because the transaction already started.
@[heap]
pub struct OrmTx {
mut:
	state &OrmTxState
}

@[heap]
struct OrmTxState {
mut:
	tx       &Tx = unsafe { nil }
	orm_conn orm.Connection
}

// new_orm_tx wraps an active transaction as an ORM transactional connection.
// It fails when the transaction already finished or when its driver does not
// implement OrmDriver.
pub fn new_orm_tx(tx &Tx) !&OrmTx {
	mut tx_state := tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut conn := tx_state.conn
	orm_conn := conn.orm_connection()!
	return &OrmTx{
		state: &OrmTxState{
			tx:       tx
			orm_conn: orm_conn
		}
	}
}

// select runs an ORM SELECT on the transaction's pinned connection.
pub fn (mut o OrmTx) select(config orm.SelectConfig, data orm.QueryData, where orm.QueryData) ![][]orm.Primitive {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	return orm_conn.select(config, data, where)
}

// select_plan runs a full SQL plan on the transaction's pinned connection when
// it supports orm.PlanConnection; otherwise it returns an explicit error.
pub fn (mut o OrmTx) select_plan(config orm.SelectConfig, plan &orm.SqlQuery) ![][]orm.Primitive {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	if orm_conn is orm.PlanConnection {
		mut plan_conn := orm_conn as orm.PlanConnection
		return plan_conn.select_plan(config, plan)
	}
	return error('db: the transaction ORM connection does not support full SQL plans')
}

// insert runs an ORM INSERT on the transaction's pinned connection.
pub fn (mut o OrmTx) insert(table orm.Table, data orm.QueryData) ! {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.insert(table, data)!
}

// update runs an ORM UPDATE on the transaction's pinned connection.
pub fn (mut o OrmTx) update(table orm.Table, data orm.QueryData, where orm.QueryData) ! {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.update(table, data, where)!
}

// delete runs an ORM DELETE on the transaction's pinned connection.
pub fn (mut o OrmTx) delete(table orm.Table, where orm.QueryData) ! {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.delete(table, where)!
}

// create runs ORM table creation on the transaction's pinned connection.
pub fn (mut o OrmTx) create(table orm.Table, fields []orm.TableField) ! {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.create(table, fields)!
}

// drop runs ORM table destruction on the transaction's pinned connection.
pub fn (mut o OrmTx) drop(table orm.Table) ! {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	orm_conn.drop(table)!
}

// last_id returns the last inserted id of the transaction's pinned
// connection, or 0 after the transaction finished.
pub fn (mut o OrmTx) last_id() int {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	if tx_state.done || isnil(tx_state.conn) {
		return 0
	}
	mut orm_conn := state.orm_conn
	return orm_conn.last_id()
}

// execute runs a raw SQL query on the transaction's pinned connection.
pub fn (mut o OrmTx) execute(query string) ![]orm.Row {
	mut state := o.state
	mut tx_state := state.tx.state
	tx_state.mu.lock()
	defer { tx_state.mu.unlock() }
	tx_state.ensure_active()!
	mut orm_conn := state.orm_conn
	return orm_conn.execute(query)
}

// orm_begin does nothing because the wrapped db.Tx already began its
// transaction. It exists so OrmTx satisfies orm.TransactionalConnection.
pub fn (mut o OrmTx) orm_begin() ! {
}

// orm_commit commits the wrapped transaction.
pub fn (mut o OrmTx) orm_commit() ! {
	mut state := o.state
	mut tx := state.tx
	tx.commit()!
}

// orm_rollback rolls back the wrapped transaction. It does nothing when the
// transaction already finished, so a failed orm_commit stays the reported error.
pub fn (mut o OrmTx) orm_rollback() ! {
	mut state := o.state
	mut tx := state.tx
	mut tx_state := tx.state
	tx_state.mu.lock()
	done := tx_state.done
	tx_state.mu.unlock()
	if done {
		return
	}
	tx.rollback()!
}

// orm_savepoint creates a savepoint inside the wrapped transaction.
pub fn (mut o OrmTx) orm_savepoint(name string) ! {
	mut state := o.state
	mut tx := state.tx
	tx.savepoint(name)!
}

// orm_rollback_to rolls back to a savepoint inside the wrapped transaction.
pub fn (mut o OrmTx) orm_rollback_to(name string) ! {
	mut state := o.state
	mut tx := state.tx
	tx.rollback_to(name)!
}

// orm_release_savepoint releases a savepoint inside the wrapped transaction.
pub fn (mut o OrmTx) orm_release_savepoint(name string) ! {
	mut state := o.state
	mut tx := state.tx
	tx.release_savepoint(name)!
}
