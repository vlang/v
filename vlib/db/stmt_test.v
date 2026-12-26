module db

import sync

@[heap]
struct StmtTestState {
mut:
	mu              &sync.Mutex = sync.new_mutex()
	opened          int
	prepares        int
	closed_prepared int
	execs           int
	resets          int
	closed_drivers  int
	fail_prepare    bool
	fail_reset      bool
	probe_close     bool
	close_entered   chan bool = chan bool{cap: 1}
	close_resume    chan bool = chan bool{cap: 1}
}

struct StmtTestFactory {
	state &StmtTestState
}

fn (factory StmtTestFactory) connect() !&Driver {
	mut state := factory.state
	state.mu.lock()
	state.opened++
	id := state.opened
	state.mu.unlock()
	return &StmtTestDriver{
		id:    id
		state: state
	}
}

@[heap]
struct StmtTestDriver {
	id int
mut:
	state &StmtTestState
}

fn (mut driver StmtTestDriver) exec(_ string) ![]DriverRow {
	return [DriverRow{
		vals:  [driver.id.str()]
		names: ['id']
	}]
}

fn (mut driver StmtTestDriver) exec_one(query string) !DriverRow {
	return driver.exec(query)![0]
}

fn (mut driver StmtTestDriver) exec_param_many(_ string, params []string) ![]DriverRow {
	return [DriverRow{
		vals:  params
		names: ['param']
	}]
}

fn (mut driver StmtTestDriver) validate() !bool {
	return true
}

fn (mut driver StmtTestDriver) reset() ! {
	mut state := driver.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.resets++
	if state.fail_reset {
		return error('test: reset failed')
	}
}

fn (mut driver StmtTestDriver) close() ! {
	mut state := driver.state
	state.mu.lock()
	defer { state.mu.unlock() }
	state.closed_drivers++
}

fn (mut driver StmtTestDriver) prepare(query string) !PreparedStmt {
	mut state := driver.state
	state.mu.lock()
	defer { state.mu.unlock() }
	if state.fail_prepare {
		return error('test: prepare failed')
	}
	state.prepares++
	return &StmtTestPrepared{
		driver_id: driver.id
		query:     query
		state:     state
	}
}

@[heap]
struct StmtTestPrepared {
	driver_id int
	query     string
mut:
	state  &StmtTestState
	closed bool
}

fn (mut prepared StmtTestPrepared) exec(params []string) ![]DriverRow {
	mut state := prepared.state
	state.mu.lock()
	defer { state.mu.unlock() }
	if prepared.closed {
		return error('test: prepared statement is closed')
	}
	state.execs++
	return [DriverRow{
		vals:  [prepared.driver_id.str(), params.join(',')]
		names: ['id', 'params']
	}]
}

fn (mut prepared StmtTestPrepared) exec_one(params []string) !DriverRow {
	rows := prepared.exec(params)!
	return rows[0]
}

fn (mut prepared StmtTestPrepared) close() ! {
	mut state := prepared.state
	if state.probe_close {
		state.close_entered <- true
		_ := <-state.close_resume
	}
	state.mu.lock()
	defer { state.mu.unlock() }
	if prepared.closed {
		return error('test: prepared statement closed twice')
	}
	prepared.closed = true
	state.closed_prepared++
}

@[heap]
struct FallbackState {
mut:
	mu    &sync.Mutex = sync.new_mutex()
	calls int
}

struct FallbackFactory {
	state &FallbackState
}

fn (factory FallbackFactory) connect() !&Driver {
	return &FallbackDriver{
		state: factory.state
	}
}

@[heap]
struct FallbackDriver {
mut:
	state &FallbackState
}

fn (mut driver FallbackDriver) exec(query string) ![]DriverRow {
	return driver.exec_param_many(query, [])
}

fn (mut driver FallbackDriver) exec_one(query string) !DriverRow {
	return driver.exec(query)![0]
}

fn (mut driver FallbackDriver) exec_param_many(_ string, params []string) ![]DriverRow {
	mut state := driver.state
	state.mu.lock()
	state.calls++
	state.mu.unlock()
	if params == ['empty'] {
		return []DriverRow{}
	}
	return [DriverRow{
		vals:  params
		names: ['param']
	}]
}

fn (mut driver FallbackDriver) validate() !bool {
	return true
}

fn (mut driver FallbackDriver) reset() ! {
}

fn (mut driver FallbackDriver) close() ! {
}

fn stmt_worker(mut statement Stmt, worker int, iterations int, results chan string) {
	for i in 0 .. iterations {
		rows := statement.exec(['${worker}', '${i}']) or {
			results <- err.msg()
			return
		}
		if rows.len != 1 {
			results <- 'unexpected row count'
			return
		}
	}
	results <- 'ok'
}

fn test_stmt_prepares_lazily_once_per_connection() {
	state := &StmtTestState{}
	mut database := new_db(StmtTestFactory{state}, max_open_conns: 1, max_idle_conns: 1)
	defer { database.close() or {} }
	mut statement := database.prepare('select value')!
	assert state.prepares == 0, 'prepare must be lazy'
	first := statement.exec(['a'])!
	assert state.prepares == 1
	assert first[0].val(1) == 'a'
	assert database.stats().in_use == 0, 'exec must return its connection to the pool'
	second := statement.exec(['b'])!
	assert state.prepares == 1, 'the same connection must reuse its handle'
	assert second[0].val(1) == 'b'
	row := statement.exec_one(['c'])!
	assert row.val(1) == 'c'
	assert state.prepares == 1
	statement.close()!
	assert state.closed_prepared == 1
	assert state.execs == 3
}

fn test_stmt_use_after_close_returns_error() {
	state := &StmtTestState{}
	mut database := new_db(StmtTestFactory{state}, max_open_conns: 1)
	defer { database.close() or {} }
	mut statement := database.prepare('select value')!
	statement.exec(['a'])!
	statement.close()!
	if _ := statement.exec(['b']) {
		assert false, 'exec after close must fail'
	} else {
		assert err.msg() == 'db: statement is closed'
	}
	if _ := statement.exec_one(['b']) {
		assert false, 'exec_one after close must fail'
	} else {
		assert err.msg() == 'db: statement is closed'
	}
	// close is idempotent
	statement.close()!
	assert state.closed_prepared == 1
}

fn test_stmt_requires_a_query() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' })
	defer { database.close() or {} }
	if _ := database.prepare('  ') {
		assert false, 'an empty query must be rejected'
	} else {
		assert err.msg() == 'db: statement query must not be empty'
	}
}

fn test_stmt_concurrent_use_prepares_at_most_one_handle_per_connection() {
	state := &StmtTestState{}
	mut database := new_db(StmtTestFactory{state}, max_open_conns: 4, max_idle_conns: 4)
	defer { database.close() or {} }
	mut statement := database.prepare('select value')!
	workers := 8
	iterations := 5
	results := chan string{cap: workers}
	mut threads := []thread{cap: workers}
	for worker in 0 .. workers {
		threads << spawn stmt_worker(mut statement, worker, iterations, results)
	}
	for _ in 0 .. workers {
		result := <-results
		assert result == 'ok', result
	}
	for worker_thread in threads {
		worker_thread.wait()
	}
	assert state.execs == workers * iterations
	assert state.prepares > 0
	assert state.prepares <= 4, 'at most one handle per physical connection'
	statement.close()!
	assert state.closed_prepared == state.prepares
}

fn test_stmt_closes_handles_when_a_connection_is_discarded() {
	mut state := &StmtTestState{}
	mut database := new_db(StmtTestFactory{state}, max_open_conns: 1)
	defer { database.close() or {} }
	mut statement := database.prepare('select value')!
	statement.exec(['a'])!
	assert state.prepares == 1
	state.fail_reset = true
	statement.exec(['b'])!
	assert state.closed_prepared == 1, 'the discarded connection must release its handle'
	state.fail_reset = false
	statement.exec(['c'])!
	assert state.prepares == 2, 'a replacement connection prepares its own handle'
	statement.close()!
	assert state.closed_prepared == 2
}

fn test_stmt_falls_back_without_prepare_support() {
	state := &FallbackState{}
	mut database := new_db(FallbackFactory{state}, max_open_conns: 1)
	defer { database.close() or {} }
	mut statement := database.prepare('select ?')!
	rows := statement.exec(['a', 'b'])!
	assert rows[0].values() == ['a', 'b']
	row := statement.exec_one(['c'])!
	assert row.val(0) == 'c'
	assert state.calls == 2, 'the fallback executes through exec_param_many'
	statement.close()!
}

fn test_stmt_fallback_exec_one_returns_err_no_rows() {
	state := &FallbackState{}
	mut database := new_db(FallbackFactory{state}, max_open_conns: 1)
	defer { database.close() or {} }
	mut statement := database.prepare('select ?')!
	if _ := statement.exec_one(['empty']) {
		assert false, 'exec_one must fail when the query returns no rows'
	} else {
		assert err is ErrNoRows
	}
	statement.close()!
}

fn test_stmt_prepare_failure_is_not_cached() {
	mut state := &StmtTestState{ fail_prepare: true }
	mut database := new_db(StmtTestFactory{state}, max_open_conns: 1)
	defer { database.close() or {} }
	mut statement := database.prepare('select value')!
	if _ := statement.exec(['a']) {
		assert false, 'prepare failure must be reported'
	} else {
		assert err.msg() == 'test: prepare failed'
	}
	state.fail_prepare = false
	statement.exec(['b'])!
	assert state.prepares == 1
	statement.close()!
}

fn test_sqlite_driver_supports_prepared_statements() {
	mut driver := open(DriverConfig{ kind: .sqlite, path: ':memory:' })!
	defer { driver.close() or {} }
	assert driver is PrepareDriver, 'the built-in sqlite driver must prepare statements'
}

fn test_stmt_after_database_close_reports_pool_closed() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' })
	mut statement := database.prepare('select 1')!
	database.close()!
	if _ := statement.exec([]) {
		assert false, 'a statement must not use a closed pool'
	} else {
		assert err.msg() == 'db: pool is closed'
	}
	statement.close()!
}

fn test_stmt_sqlite_exec_and_exec_one() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
		max_idle_conns: 1
	)
	defer { database.close() or {} }
	database.exec('CREATE TABLE users (id INTEGER PRIMARY KEY, name TEXT)')!
	mut insert := database.prepare('INSERT INTO users (name) VALUES (?)')!
	insert.exec(['alice'])!
	insert.exec(['bob'])!
	mut select_stmt := database.prepare('select name FROM users WHERE id = ?')!
	row := select_stmt.exec_one(['2'])!
	assert row.val(0) == 'bob'
	rows := select_stmt.exec(['1'])!
	assert rows.len == 1
	assert rows[0].val(0) == 'alice'
	if _ := select_stmt.exec_one(['99']) {
		assert false, 'a missing row must be an error'
	} else {
		assert err is ErrNoRows
	}
	insert.close()!
	select_stmt.close()!
	if _ := select_stmt.exec(['1']) {
		assert false
	} else {
		assert err.msg() == 'db: statement is closed'
	}
}

fn sqlite_stmt_worker(mut statement Stmt, worker int, results chan string) {
	for i in 0 .. 5 {
		statement.exec(['${worker}-${i}']) or {
			results <- err.msg()
			return
		}
	}
	results <- 'ok'
}

fn test_stmt_sqlite_concurrent_use() {
	mut database := open_pooled(DriverConfig{ kind: .sqlite, path: ':memory:' },
		max_open_conns: 1
		max_idle_conns: 1
	)
	defer { database.close() or {} }
	database.exec('CREATE TABLE items (name TEXT)')!
	mut insert := database.prepare('INSERT INTO items (name) VALUES (?)')!
	workers := 4
	results := chan string{cap: workers}
	mut threads := []thread{cap: workers}
	for worker in 0 .. workers {
		threads << spawn sqlite_stmt_worker(mut insert, worker, results)
	}
	for _ in 0 .. workers {
		result := <-results
		assert result == 'ok', result
	}
	for worker_thread in threads {
		worker_thread.wait()
	}
	count := database.exec_one('select COUNT(*) FROM items')!
	assert count.val(0) == '20'
	insert.close()!
}

fn stmt_close_worker(mut statement Stmt) {
	statement.close() or { panic(err) }
}

fn test_stmt_close_serializes_with_the_next_lease() {
	state := &StmtTestState{
		probe_close: true
	}
	mut database := new_db(StmtTestFactory{state}, max_open_conns: 1)
	defer { database.close() or {} }
	mut statement := database.prepare('select value')!
	statement.exec(['a'])!
	mut conn := database.acquire()!
	defer { conn.close() or {} }
	worker := spawn stmt_close_worker(mut statement)
	_ := <-state.close_entered
	// A different checkout must not enter the driver while close is
	// issuing a command on that same physical connection.
	acquired := conn.state.mu.try_lock()
	if acquired {
		conn.state.mu.unlock()
	}
	state.close_resume <- true
	worker.wait()
	assert !acquired
	assert state.closed_prepared == 1
	assert conn.exec_one('id')!.val(0) == '1'
}
