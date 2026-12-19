// vtest build: present_sqlite3?
import db.sqlite
import time

@[table: 'bind_items']
struct BindItem {
	id   int @[primary; sql: serial]
	name string
	gone ?string
}

fn test_where_in_binds_every_array_element() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table BindItem
	}!
	for name in ['alpha', 'beta', 'gamma'] {
		item := BindItem{
			name: name
		}
		sql db {
			insert item into BindItem
		}!
	}
	ids := [1, 3]
	by_id := sql db {
		select from BindItem where id in ids order by id
	}!
	assert by_id.map(it.name) == ['alpha', 'gamma']
	names := ['alpha', 'beta']
	by_name := sql db {
		select from BindItem where name in names order by name
	}!
	assert by_name.map(it.name) == ['alpha', 'beta']
	rest := sql db {
		select from BindItem where name !in names order by name
	}!
	assert rest.map(it.name) == ['gamma']
	// the NULL check before the IN does not consume a bind position
	kept := sql db {
		select from BindItem where gone is none && id in ids order by id
	}!
	assert kept.map(it.name) == ['alpha', 'gamma']
}

@[table: 'bind_nullable_rows']
struct BindNullableRow {
	id    int @[primary; sql: serial]
	name  string
	note  ?string
	score ?f64
	count ?int
	big   ?i64
}

fn test_orm_null_values_round_trip() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table BindNullableRow
	}!
	empty := BindNullableRow{
		name: 'empty'
	}
	sql db {
		insert empty into BindNullableRow
	}!
	filled := BindNullableRow{
		name:  'filled'
		note:  'note'
		score: 1.5
	}
	sql db {
		insert filled into BindNullableRow
	}!
	rows := sql db {
		select from BindNullableRow order by id
	}!
	assert rows.len == 2
	assert rows[0].note == none
	assert rows[0].score == none
	assert rows[0].count == none
	assert rows[0].big == none
	assert rows[1].note or { '' } == 'note'
	assert rows[1].score or { 0.0 } == 1.5
	sql db {
		update BindNullableRow set note = none, score = none where id == 2
	}!
	updated := sql db {
		select from BindNullableRow where id == 2
	}!
	assert updated[0].note == none
	assert updated[0].score == none
}

@[table: 'bind_time_rows']
struct BindTimeRow {
	id      int @[primary; sql: serial]
	created time.Time
	seen    ?time.Time
}

fn test_time_values_round_trip() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table BindTimeRow
	}!
	row := BindTimeRow{
		created: time.unix(1700000000)
	}
	sql db {
		insert row into BindTimeRow
	}!
	rows := sql db {
		select from BindTimeRow
	}!
	assert rows.len == 1
	assert rows[0].created.unix() == 1700000000
	assert rows[0].seen == none
}

@[table: 'bind_blob_holders']
struct BindBlobHolder {
	id   int @[primary; sql: serial]
	data string
}

fn test_blob_bytes_round_trip() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table BindBlobHolder
	}!
	// a NUL byte and a non-UTF-8 byte must survive binding and reading
	binary := [u8(0x61), 0x00, 0x62, 0xff].bytestr()
	holder := BindBlobHolder{
		data: binary
	}
	sql db {
		insert holder into BindBlobHolder
	}!
	assert db.q_string('select hex(data) from bind_blob_holders')! == '610062FF'
	rows := sql db {
		select from BindBlobHolder
	}!
	assert rows.len == 1
	assert rows[0].data.len == 4
	assert rows[0].data == binary
	// a BLOB value reads back with all of its bytes too
	db.exec("insert into bind_blob_holders (data) values (X'610062')")!
	blobs := sql db {
		select from BindBlobHolder where id == 2
	}!
	assert blobs[0].data == [u8(0x61), 0x00, 0x62].bytestr()
}
