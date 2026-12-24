// vtest build: present_sqlite3?
import db.sqlite

fn test_sqlite_serialize_round_trip() {
	mut db := sqlite.connect(':memory:')!
	db.exec('create table notes (id integer primary key, body text)')!
	db.exec("insert into notes (body) values ('hello')")!
	mut bytes := db.to_bytes()!
	assert bytes.len > 16
	assert bytes[..15].bytestr() == 'SQLite format 3'
	assert bytes[15] == 0

	mut db2 := sqlite.connect_from_bytes(bytes)!
	// The reopened database owns a copy: destroying the source bytes must
	// not affect it.
	for i in 0 .. bytes.len {
		bytes[i] = 0
	}
	assert db2.q_string('select body from notes where id = 1')! == 'hello'
	// Deserialized databases stay writable.
	db2.exec("insert into notes (body) values ('world')")!
	assert db2.q_int('select count(*) from notes')! == 2
	bytes2 := db2.to_bytes()!
	db2.close()!

	mut db3 := sqlite.connect_from_bytes(bytes2)!
	assert db3.q_int('select count(*) from notes')! == 2
	db3.close()!
	db.close()!
}

fn test_sqlite_connect_from_bytes_rejects_invalid_data() {
	mut rejected := 0
	sqlite.connect_from_bytes([]u8{}) or { rejected += 1 }
	sqlite.connect_from_bytes([u8(1), 2, 3]) or { rejected += 1 }
	sqlite.connect_from_bytes('not a database image at all........'.bytes()) or { rejected += 1 }
	assert rejected == 3
}
