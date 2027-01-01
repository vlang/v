// vtest build: present_sqlite3?
// vtest vflags: -w
// The connection pool test calls the deprecated pool API on purpose.
import db.sqlite
import orm

fn test_row_accessors_and_column_metadata() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table people (id integer primary key, name text, score real, note text)')!
	db.exec("insert into people (name, score, note) values ('Ada', 9.5, null)")!
	db.exec("insert into people (name, score, note) values ('Bob', null, 'x')")!
	rows := db.exec('select id as person_id, name, score, note from people order by id')!
	assert rows.len == 2
	assert rows[0].names == ['person_id', 'name', 'score', 'note']
	// each row owns its column names, so freeing rows independently is safe
	assert unsafe { &rows[0].names[0] } != unsafe { &rows[1].names[0] }
	assert rows[0].val(0) == '1'
	assert rows[0].val(1) == 'Ada'
	assert rows[0].val(2) == '9.5'
	// NULL columns read as empty strings
	assert rows[0].val(3) == ''
	assert rows[1].val(2) == ''
	assert rows[0].values() == ['1', 'Ada', '9.5', '']
	assert rows[0].get_string('name') == 'Ada'
	assert rows[0].get_string('note') == ''
	assert rows[0].get_string('missing') == ''
	assert rows[0].get_int('person_id') == 1
	assert rows[0].get_int('missing') == 0
	// values() returns a copy
	mut values := rows[0].values()
	values[0] = 'changed'
	assert rows[0].val(0) == '1'
	// a named column without a value at its index reads as empty
	sparse := sqlite.Row{
		names: ['name']
	}
	assert sparse.get_string('name') == ''
}

fn test_exec_map_keeps_names_and_nulls() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table m (id integer, label text)')!
	db.exec("insert into m values (1, 'one'), (2, null)")!
	rows := db.exec_map('select id, label from m order by id')!
	assert rows.len == 2
	assert rows[0]['id'] == '1'
	assert rows[0]['label'] == 'one'
	// NULL columns read as empty strings
	assert rows[1]['label'] == ''
}

fn test_q_string_handles_null_and_no_rows() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	assert db.q_string('select null')! == ''
	assert db.q_string("select ''")! == ''
	db.q_string('select 1 where 0') or {
		assert err.code() == sqlite.sqlite_done
		return
	}
	assert false, 'a query without rows should fail'
}

fn test_exec_reports_prepare_and_step_errors() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	if _ := db.exec('select * from missing_table') {
		assert false, 'exec should report a missing table'
	} else {
		assert err.code() == int(sqlite.Result.error)
		assert err.msg().contains('no such table')
	}
	// exec_none returns -1 when the statement cannot be prepared
	assert db.exec_none('select * from missing_table') == -1
	if _ := db.exec_one('select 1 where 0') {
		assert false, 'exec_one should report an empty result'
	} else {
		assert err.code() == sqlite.sqlite_done
		assert err.msg() == 'No rows'
	}
}

fn test_exec_param_many_binds_parameters() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table p (a text, b text)')!
	db.exec_param_many('insert into p values (?, ?)', ['1', '2'])!
	rows := db.exec_param_many('select a, b from p where a = ? and b = ?', ['1', '2'])!
	assert rows.len == 1
	assert rows[0].vals == ['1', '2']
	// more parameters than placeholders is a bind error
	if _ := db.exec_param_many('select ?', ['a', 'b']) {
		assert false, 'binding past the last placeholder should fail'
	} else {
		assert err.code() == int(sqlite.Result.range)
	}
}

fn test_exec_param_many_reuses_the_statement_across_parameter_rows() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	rows := db.exec_param_many('select ? as value', [['a'], ['b'], ['c']])!
	assert rows.len == 3
	assert rows.map(it.vals) == [['a'], ['b'], ['c']]
}

fn test_exec_param2_binds_both_parameters() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table pair (k text, v text)')!
	db.exec_param2('insert into pair values (?, ?)', 'key', 'value')!
	rows := db.exec_param2('select v from pair where k = ? and v = ?', 'key', 'value')!
	assert rows.len == 1
	assert rows[0].vals == ['value']
}

fn test_create_table_is_idempotent_and_reports_bad_columns() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.create_table('widgets', ['id integer primary key', "name text not null default 'none'"])!
	// create table if not exists keeps the first definition
	db.create_table('widgets', ['id integer primary key'])!
	assert db.tables()! == ['widgets']
	assert db.columns('widgets')! == ['id', 'name']
	db.create_table('broken', ['this is not valid sql']) or {
		assert err.code() == int(sqlite.Result.error)
		return
	}
	assert false, 'invalid column definitions should fail'
}

fn test_synchronization_mode_sets_the_pragma() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.synchronization_mode(.off)!
	assert db.q_int('pragma synchronous')! == 0
	db.synchronization_mode(.normal)!
	assert db.q_int('pragma synchronous')! == 1
	db.synchronization_mode(.full)!
	assert db.q_int('pragma synchronous')! == 2
}

fn test_connection_pool_lends_and_reclaims_connections() {
	mut pool := sqlite.new_connection_pool(':memory:', 2)!
	mut first := pool.acquire()!
	mut second := pool.acquire()!
	assert first.validate()!
	assert second.validate()!
	pool.release(first)
	mut third := pool.acquire()!
	assert third.validate()!
	pool.release(second)
	pool.release(third)
	pool.close()
}

fn test_schema_snapshot_handles_indexes_and_missing_keys() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table pair (a integer, b integer, unique (a, b))')!
	db.exec('create index pair_a on pair (a)')!
	db.exec('create table lone (id integer primary key, email text unique)')!
	db.exec('create table parent (x integer)')!
	db.exec('create table child (id integer primary key, pid integer references parent)')!
	snapshot := db.schema_snapshot()!
	pair := snapshot.table('pair') or { panic('pair is missing') }
	for column in pair.columns {
		assert !column.is_unique, '${column.name} must not be unique from a composite index'
	}
	lone := snapshot.table('lone') or { panic('lone is missing') }
	email := lone.column('email') or { panic('email is missing') }
	assert email.is_unique
	child := snapshot.table('child') or { panic('child is missing') }
	assert child.foreign_keys.len == 1
	// the referenced table has no primary key to point at
	assert child.foreign_keys[0].ref_column == ''
}

fn test_execute_returns_orm_rows() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table t (id integer, name text)')!
	db.exec("insert into t values (1, 'one'), (2, 'two')")!
	rows := db.execute('select id, name from t order by id')!
	assert rows.len == 2
	assert rows[0] == orm.Row{
		vals:  ['1', 'one']
		names: ['id', 'name']
	}
	assert rows[1].vals == ['2', 'two']
}

fn test_exec_param_many_respects_query_len_on_non_nul_terminated_view() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	buf := 'SELECT ?1 || 99'.bytes()
	// Slice view of "SELECT ?1" without a trailing NUL byte at index 9.
	query := unsafe { tos(buf.data, 9) }
	rows := db.exec_param_many(query, ['42'])!
	assert rows.len == 1
	assert rows[0].vals == ['42']
}

fn test_exec_param_many_accepts_empty_sql() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	for query in ['', '  ', '-- nothing', ';'] {
		rows := db.exec_param_many(query, []string{}) or {
			assert false, err.msg()
			return
		}
		assert rows.len == 0
		assert db.exec_param_many(query, [[]string{}])!.len == 0
		stmt := db.prepare_stmt(query)!
		assert stmt.exec_param_many([]string{})!.len == 0
		stmt.close()
	}
}

fn test_exec_param_many_clears_bindings_between_rows() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	rows := db.exec_param_many('select ?, ? is null', [['1', 'value'], ['2'], ['3', '']])!
	assert rows[0].vals == ['1', '0']
	assert rows[1].vals == ['2', '1']
	assert rows[2].vals == ['3', '0']
}

fn test_query_results_preserve_embedded_zero_bytes() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	value := 'A\x00B'
	assert db.exec("select x'410042', cast(x'410042' as text)")![0].vals == [value, value]
	assert db.exec_map("select x'410042' as data")![0]['data'] == value
	assert db.q_string("select x'410042'")! == value
	assert db.exec_param('select ?', value)![0].vals == [value]
	rows := db.exec_param_many('select ?', [[value], ['\x00end']])!
	assert rows[0].vals == [value]
	assert rows[1].vals == ['\x00end']
}
