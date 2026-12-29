// vtest build: started_mssql?
module mssql

import orm

// These tests need only the ODBC headers to compile; they run without a live
// SQL Server. Network tests live in mssql_test.v and mssql_orm_test.v.

fn test_select_pagination_parameter_order_and_count() {
	data := orm.QueryData{
		data: [orm.Primitive(2), orm.Primitive(1)]
	}
	params, count := mssql_select_data_params(orm.SelectConfig{ has_limit: true, has_offset: true }, data)
	assert count == 2
	assert (params[0] or { '' }) == '1'
	assert (params[1] or { '' }) == '2'
	limit := orm.QueryData{ data: [orm.Primitive(2)] }
	_, limit_count := mssql_select_data_params(orm.SelectConfig{ has_limit: true }, limit)
	assert limit_count == 1
	_, no_count := mssql_select_data_params(orm.SelectConfig{}, orm.QueryData{})
	assert no_count == 0
}

fn test_is_insert_stmt_detects_plain_inserts() {
	assert is_insert_stmt('INSERT INTO "users" ("name") VALUES (?)')
	assert is_insert_stmt('insert into "users" ("name") values (?)')
	assert is_insert_stmt('  INSERT INTO "users" ("name") VALUES (?)  ')
	assert is_insert_stmt('INSERT INTO "t" ("a") VALUES (?), (?)')
}

fn test_is_insert_stmt_rejects_other_batches() {
	assert !is_insert_stmt('')
	assert !is_insert_stmt('SELECT SCOPE_IDENTITY()')
	assert !is_insert_stmt('select * from "users"')
	assert !is_insert_stmt('UPDATE "users" SET "name" = ?')
	assert !is_insert_stmt('DELETE FROM "users"')
	// OUTPUT batches already return rows, so exec passes them through
	// unchanged instead of appending an identity lookup.
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT INSERTED."id" VALUES (?)')
	assert !is_insert_stmt('insert into "t" ("a") output deleted."id" values (?)')
}

fn test_insert_batch_query_keeps_identity_in_scope() {
	q := 'INSERT INTO "users" ("name") VALUES (?) -- comment'
	batch := insert_batch_query(q)
	assert batch == q + '\n; SELECT SCOPE_IDENTITY() AS v_insert_identity'
	// The appended lookup takes no parameters, so the bind count is unchanged.
	assert batch.count('?') == q.count('?')
}

fn test_indicator_is_null() {
	// i64(-1) reads back as SQL_NULL_DATA on every target: a 64-bit driver
	// fills the whole cell, and a 32-bit driver's four 0xFF bytes fill the
	// low half of a -1 cell too.
	assert indicator_is_null(i64(-1))
	assert !indicator_is_null(i64(0))
	assert !indicator_is_null(i64(4))
}

fn test_indicator_is_null_32_matches_narrow_sqllen_write() {
	// A 32-bit driver writes four 0xFF bytes into a zeroed eight-byte cell
	// (little-endian); comparing the whole cell with -1 missed this NULL.
	assert indicator_is_null_32(i64(0x0000_0000_ffff_ffff))
	assert indicator_is_null_32(i64(-1))
	assert !indicator_is_null_32(i64(0))
	assert !indicator_is_null_32(i64(4))
	// High-half garbage must not leak into the verdict.
	assert !indicator_is_null_32(i64(0x0000_0001_0000_0000))
}

fn test_prepared_stmt_rejects_exec_after_close() {
	// A zero handle never reaches ODBC: the closed check runs first.
	mut stmt := PreparedStmt{}
	stmt.close()
	stmt.close() // idempotent
	if _ := stmt.exec([]) {
		assert false, 'exec after close must fail'
	} else {
		assert err.msg() == 'mssql: prepared statement is closed'
	}
}

fn test_prepared_stmt_validates_parameter_count() {
	// The count is fixed by SQLNumParams at prepare time; a mismatch would
	// otherwise reuse stale bindings from an earlier execution.
	mut stmt := PreparedStmt{
		param_count: 2
	}
	if _ := stmt.exec(['one']) {
		assert false, 'a parameter count mismatch must fail'
	} else {
		assert err.msg() == 'mssql: prepared statement expects 2 parameter(s), got 1'
	}
}

fn test_reserve_param_indicators_keeps_addresses_stable() {
	// ODBC retains every indicator address handed to SQLBindParameter until
	// SQLExecute, so exec preallocates all storage before the first bind.
	// This pins the invariant with more binds than the initial capacity of a
	// freshly grown array.
	mut h := HStmt{}
	n := 17
	h.reserve_param_indicators(n)
	assert h.param_indicators.len == n
	mut addrs := []voidptr{cap: n}
	for i in 0 .. n {
		addrs << voidptr(&h.param_indicators[i])
	}
	// Write through the retained addresses the way ODBC would, then confirm
	// every value landed in its own slot: storage must not have moved.
	for i in 0 .. n {
		unsafe {
			*(&i64(addrs[i])) = i64(100 + i)
		}
	}
	for i in 0 .. n {
		assert h.param_indicators[i] == i64(100 + i)
	}
}

fn test_check_savepoint_name_accepts_valid_names() {
	check_savepoint_name('sp1')!
	check_savepoint_name('_lead')!
	check_savepoint_name('A_Z09')!
	check_savepoint_name('x'.repeat(32))!
}

fn test_check_savepoint_name_rejects_bad_names() {
	for bad in ['', 'has space', 'has-dash', 'semi;colon', 'dot.name', '9lead', 'x'.repeat(33),
		'ünïcodé'] {
		mut failed := false
		check_savepoint_name(bad) or { failed = true }
		assert failed, 'expected savepoint name to be rejected: `${bad}`'
	}
}

fn test_is_insert_stmt_detects_output_with_any_whitespace() {
	// Single-space control: the only form a literal substring check catches.
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT INSERTED."id" VALUES (?)')
	// Any whitespace (newlines, tabs, repeated spaces) may separate the keywords.
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT\nINSERTED."id" VALUES (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT  INSERTED."id" VALUES (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") output\tdeleted."id" values (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT\r\nINSERTED."id" VALUES (?)')
	assert !is_insert_stmt('insert into "t" ("a") output deleted."id" values (?)')
}

fn test_is_insert_stmt_detects_any_output_expression() {
	// The output list need not start with INSERTED/DELETED.
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT $action, INSERTED."id" VALUES (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT UPPER(INSERTED."name") VALUES (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT (INSERTED."id") VALUES (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT INSERTED.* VALUES (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT DELETED."id" INTO @ids VALUES (?)')
}

fn test_is_insert_stmt_skips_output_in_comments() {
	// A commented-out OUTPUT is not a clause: the identity lookup stays.
	assert is_insert_stmt('INSERT INTO "t" ("a") -- OUTPUT INSERTED."id"\nVALUES (?)')
	assert is_insert_stmt('INSERT INTO "t" ("a") /* OUTPUT INSERTED."id" */ VALUES (?)')
	// A comment between the keyword and the list does not hide the clause.
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT /* row */ INSERTED."id" VALUES (?)')
	assert !is_insert_stmt('INSERT INTO "t" ("a") OUTPUT -- row\nINSERTED."id" VALUES (?)')
	// Block comments nest in T-SQL.
	assert is_insert_stmt('INSERT INTO "t" /* a /* OUTPUT */ b */ ("a") VALUES (?)')
	// A bare trailing OUTPUT carries no expression list.
	assert is_insert_stmt('INSERT INTO "t" ("a") VALUES (?) OUTPUT')
}

fn test_is_insert_stmt_handles_escaped_identifier_delimiters() {
	// The closing delimiter is escaped by doubling: ]] inside [...], "" inside
	// "...". Both identifiers contain `output`.
	assert is_insert_stmt('INSERT INTO [out]]put] ("a") VALUES (?)')
	assert is_insert_stmt('INSERT INTO "out""put" ("a") VALUES (?)')
	// The escaped identifier does not swallow the real clause after it.
	assert !is_insert_stmt('INSERT INTO [out]]put] ("a") OUTPUT INSERTED."id" VALUES (?)')
}

fn test_is_insert_stmt_ignores_output_in_string_literal() {
	// Keywords inside a string literal are data, not a clause: the identity
	// lookup must still be appended.
	assert is_insert_stmt('INSERT INTO "t" ("n") VALUES (\'output inserted\')')
	// ... and neither are quoted identifiers.
	assert is_insert_stmt('INSERT INTO "t" ("output", "inserted") VALUES (?, ?)')
}

fn test_mssql_type_from_v_covers_unsigned_ranges() {
	// u32 max (4294967295) overflows SQL Server INT (max 2147483647).
	assert mssql_type_from_v(orm.type_idx['u32'])! == 'BIGINT'
	// u64 max (18446744073709551615) overflows BIGINT (max 9223372036854775807),
	// so an exact numeric type is required.
	assert mssql_type_from_v(orm.type_idx['u64'])! == 'NUMERIC(20,0)'
	// Signed and smaller types keep their mappings.
	assert mssql_type_from_v(orm.type_idx['bool'])! == 'BIT'
	assert mssql_type_from_v(orm.type_idx['u8'])! == 'SMALLINT'
	assert mssql_type_from_v(orm.type_idx['int'])! == 'INT'
	assert mssql_type_from_v(orm.type_idx['u16'])! == 'INT'
	assert mssql_type_from_v(orm.type_idx['i64'])! == 'BIGINT'
	assert mssql_type_from_v(orm.type_string)! == 'NVARCHAR(450)'
}

fn test_mssql_unsigned_max_values_fit_generated_schema() {
	max_u32 := ~u32(0)
	u32_bound := mssql_primitive_params(orm.Primitive(max_u32))
	assert u32_bound.len == 1
	if s := u32_bound[0] {
		assert s == '4294967295'
	} else {
		assert false, 'u32 max must bind as a value, not NULL'
	}
	assert mssql_type_from_v(orm.type_idx['u32'])! == 'BIGINT'
	max_u64 := ~u64(0)
	u64_bound := mssql_primitive_params(orm.Primitive(max_u64))
	assert u64_bound.len == 1
	if s := u64_bound[0] {
		assert s == '18446744073709551615'
		// NUMERIC(20,0) holds 20 digits; the u64 max is exactly 20 digits.
		assert s.len <= 20
	} else {
		assert false, 'u64 max must bind as a value, not NULL'
	}
	assert mssql_type_from_v(orm.type_idx['u64'])! == 'NUMERIC(20,0)'
}

fn test_config_formats_port_for_driver() {
	assert Config{
		driver: 'ODBC Driver 18 for SQL Server'
		server: 'localhost'
		port:   1444
	}.get_conn_str() == 'Driver={ODBC Driver 18 for SQL Server};Server=localhost,1444'
	assert Config{
		driver: 'odbc driver 17 for sql server'
		server: 'tcp:example'
		port:   1445
	}.get_conn_str() == 'Driver={odbc driver 17 for sql server};Server=tcp:example,1445'
	assert Config{
		driver: 'SQL Server'
		server: 'localhost,1450'
		port:   1444
	}.get_conn_str() == 'Driver={SQL Server};Server=localhost,1450'
	assert Config{
		driver: 'FreeTDS'
		server: 'localhost'
		port:   1444
	}.get_conn_str() == 'Driver=FreeTDS;Server=localhost;Port=1444'
}

fn test_failed_connect_releases_handles() {
	mut conn := Connection{}
	defer { conn.close() }
	empty := Connection{}
	for _ in 0 .. 2 {
		if _ := conn.connect('Driver={V Test Nonexistent ODBC Driver 37520}') {
			assert false, 'a missing driver should fail'
		} else {
			assert err.msg().contains('SQLDriverConnect()'), err.msg()
		}
		assert conn.hdbc == empty.hdbc
		assert conn.henv == empty.henv
	}
}

fn test_create_statements_keep_quoted_semicolons() {
	fields := [
		orm.TableField{
			name:  'id'
			typ:   typeof[int]().idx
			attrs: [VAttribute{ name: 'primary' }]
		},
		orm.TableField{
			name:  'note'
			typ:   typeof[string]().idx
			attrs: [
				VAttribute{ name: 'sql', has_arg: true, arg: 'a;b', kind: .string },
				VAttribute{ name: 'default', has_arg: true, arg: '`x; y`', kind: .string },
				VAttribute{ name: 'index' },
			]
		},
	]
	statements := create_statements(orm.Table{ name: 'notes' }, fields)!
	assert statements == [
		'IF NOT EXISTS (SELECT * FROM sysobjects WHERE name=\'notes\' and xtype=\'U\') CREATE TABLE "notes" ("id" INT NOT NULL, "a;b" NVARCHAR(450) DEFAULT \'x; y\' NOT NULL, PRIMARY KEY("id"));',
	]
}
