// vtest build: !musl? && !sanitize-memory-clang && !self_msan_compiler
module main

import db
import time

struct RowsPerson {
	id      int
	name    string
	age     int
	score   f64
	active  bool
	created time.Time
	total   i64
}

struct RowsNullable {
	name    ?string
	age     ?int
	score   ?f64
	active  ?bool
	created ?time.Time
}

struct RowsBadAge {
	age int
}

struct RowsMissingColumn {
	missing int
}

struct RowsUnsupported {
	id u32
}

fn rows_test_db() !&db.DB {
	mut database := db.open_pooled(db.DriverConfig{
		kind: .sqlite
		path: ':memory:'
	}, max_open_conns: 1, max_idle_conns: 1)
	database.exec('create table people (id integer primary key, name text, age integer, score real, active integer, created text, total integer)')!
	database.exec("insert into people (id, name, age, score, active, created, total) values (1, 'alice', 30, 1.5, 1, '2024-01-02 03:04:05', 100)")!
	database.exec("insert into people (id, name, age, score, active, created, total) values (2, 'bob', 40, 2.25, 0, '2024-02-03', 200)")!
	database.exec('insert into people (id, name, age, score, active, created, total) values (3, NULL, NULL, NULL, NULL, NULL, NULL)')!
	database.exec("insert into people (id, name, age, score, active, created, total) values (4, '', 0, 0.0, 0, '', 0)")!
	return database
}

fn test_rows_iteration() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query('select id, name from people order by id')!
	defer {
		rows.close()
	}

	mut names := []string{}
	mut ids := []int{}
	for rows.next() {
		ids << rows.get_int(0)!
		names << rows.get_string(1)!
	}
	assert ids == [1, 2, 3, 4]
	assert names == ['alice', 'bob', '', '']
	assert !rows.next()
	// Reaching the end closes the cursor automatically.
	if _ := rows.get_string(0) {
		assert false
	} else {
		assert err.msg().contains('closed')
	}
}

fn test_rows_column_access() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query('select id, name as person_name from people order by id')!
	defer {
		rows.close()
	}

	assert rows.columns() == ['id', 'person_name']
	assert rows.column_index('person_name')! == 1
	if _ := rows.column_index('missing') {
		assert false
	} else {
		assert err.msg().contains('not found')
	}
	assert rows.next()
	row := rows.row()!
	assert row.names == ['id', 'person_name']
	assert row.val(1) == 'alice'
	if _ := rows.get_string(99) {
		assert false
	} else {
		assert err.msg().contains('out of range')
	}
}

fn test_rows_typed_scan() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query('select id, name, age, score, active, created, total from people where id <= 2 order by id')!
	defer {
		rows.close()
	}

	assert rows.next()
	mut alice := RowsPerson{}
	rows.scan(mut alice)!
	assert alice.id == 1
	assert alice.name == 'alice'
	assert alice.age == 30
	assert alice.score == 1.5
	assert alice.active
	assert alice.total == i64(100)
	assert alice.created.year == 2024
	assert alice.created.month == 1
	assert alice.created.day == 2
	assert alice.created.hour == 3
	assert alice.created.minute == 4

	assert rows.next()
	mut bob := RowsPerson{}
	rows.scan(mut bob)!
	assert bob.id == 2
	assert bob.name == 'bob'
	assert bob.age == 40
	assert bob.score == 2.25
	assert !bob.active
	assert bob.total == i64(200)
	assert bob.created.year == 2024
	assert bob.created.month == 2
	assert bob.created.day == 3
	assert !rows.next()
}

fn test_rows_null_handling() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query('select name, age, score, active, created from people where id = 3')!
	defer {
		rows.close()
	}

	assert rows.next()
	// DriverRow carries strings only, so SQL NULL has already become ''.
	assert rows.get_string(0)! == ''
	mut null_row := RowsNullable{}
	rows.scan(mut null_row)!
	assert null_row.name == none
	assert null_row.age == none
	assert null_row.score == none
	assert null_row.active == none
	assert null_row.created == none

	// Legacy queries keep treating empty text as absent.
	mut empty_rows := database.query('select name, age, score, active, created from people where id = 4')!
	defer {
		empty_rows.close()
	}
	assert empty_rows.next()
	mut empty_row := RowsNullable{}
	empty_rows.scan(mut empty_row)!
	assert empty_row.name == none
	assert empty_row.age? == 0
	assert empty_row.score? == f64(0.0)
	assert empty_row.active? == false
	assert empty_row.created == none
}

fn test_rows_empty_result() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query('select id, name from people where id < 0')!
	defer {
		rows.close()
	}

	// DriverRow carries column names per row, so an empty result has no names.
	assert rows.columns().len == 0
	assert !rows.next()
	assert !rows.next()
	if _ := rows.get_string(0) {
		assert false
	} else {
		assert err.msg().contains('closed')
	}
}

fn test_rows_use_after_close() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query('select id from people order by id limit 1')!
	assert rows.next()
	rows.close()
	rows.close() // idempotent
	assert !rows.next()
	if _ := rows.get_string(0) {
		assert false
	} else {
		assert err.msg().contains('closed')
	}
	mut person := RowsPerson{}
	if _ := rows.scan(mut person) {
		assert false
	} else {
		assert err.msg().contains('closed')
	}
}

fn test_rows_early_close() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query('select id from people order by id')!
	assert rows.next()
	assert rows.get_int(0)! == 1
	rows.close()
	assert !rows.next()
	// The pooled connection is released as soon as query returns.
	assert database.stats().in_use == 0
}

fn test_rows_query_param_many() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query_param_many('select name from people where age > ? order by age', [
		'35',
	])!
	defer {
		rows.close()
	}

	assert rows.next()
	assert rows.get_string(0)! == 'bob'
	assert !rows.next()
}

fn test_rows_scan_errors() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}

	mut bad_age_rows := database.query("select 'abc' as age")!
	defer {
		bad_age_rows.close()
	}
	assert bad_age_rows.next()
	mut bad_age := RowsBadAge{}
	if _ := bad_age_rows.scan(mut bad_age) {
		assert false
	} else {
		assert err.msg().contains('as int')
	}

	mut missing_rows := database.query('select id from people limit 1')!
	defer {
		missing_rows.close()
	}
	assert missing_rows.next()
	mut missing := RowsMissingColumn{}
	if _ := missing_rows.scan(mut missing) {
		assert false
	} else {
		assert err.msg().contains('no matching column')
	}

	mut unsupported_rows := database.query('select id from people limit 1')!
	defer {
		unsupported_rows.close()
	}
	assert unsupported_rows.next()
	mut unsupported := RowsUnsupported{}
	if _ := unsupported_rows.scan(mut unsupported) {
		assert false
	} else {
		assert err.msg().contains('unsupported type')
	}
}

fn test_rows_typed_accessor_errors() {
	mut database := rows_test_db()!
	defer {
		database.close() or {}
	}
	mut rows := database.query("select 'not-a-bool' as flag, 'not-a-time' as stamp, 1700000000 as epoch")!
	defer {
		rows.close()
	}

	assert rows.next()
	if _ := rows.get_bool(0) {
		assert false
	} else {
		assert err.msg().contains('as bool')
	}
	if _ := rows.get_time(1) {
		assert false
	} else {
		assert err.msg().contains('as time.Time')
	}
	assert rows.get_time(2)!.unix() == i64(1700000000)
}

fn test_legacy_positional_literals() {
	legacy := db.DriverRow{['x'], ['col']}
	assert legacy.get_string('col') == 'x'
	mut cursor := db.Rows{['col'], [legacy], -1, false}
	assert cursor.next()
	assert cursor.row()!.val(0) == 'x'
}

fn test_nullable_row_preserves_sql_null_after_close() {
	mut database := rows_test_db()!
	defer { database.close() or {} }
	mut rows := database.query_nullable("select NULL as missing, '' as present", [])!
	defer { rows.close() }
	assert rows.next()
	assert rows.row()!.values() == ['', '']
	row := rows.nullable_row()!
	rows.close()
	assert row.values() == ['', '']
	assert row.is_null(0)
	assert row.val_opt(0) == none
	assert !row.is_null(1)
	assert row.val_opt(1)? == ''
	assert !row.is_null(-1)
	assert row.val_opt(2) == none
}

fn test_nullable_parameterized_scan() {
	mut database := rows_test_db()!
	defer { database.close() or {} }
	mut rows := database.query_nullable('select name, age, score, active, created from people where id >= ? order by id', ['3'])!
	defer { rows.close() }
	mut person := RowsNullable{}
	assert rows.next()
	rows.scan(mut person)!
	assert person.name == none
	assert rows.next()
	rows.scan(mut person)!
	assert person.name? == ''
	assert person.created == none
	assert !rows.next()
}
