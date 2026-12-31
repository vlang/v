// vtest build: present_h2?
import db.h2

fn test_h2_raw_jdbc_roundtrip() {
	mut conn := h2.connect(':memory:') or { panic(err) }
	defer {
		conn.close()
	}

	created := conn.exec('CREATE TABLE "People" ("id" BIGINT AUTO_INCREMENT PRIMARY KEY, "name" VARCHAR, "age" BIGINT, "note" VARCHAR)', []) or {
		panic(err)
	}
	assert created.vals.len == 0

	conn.exec('INSERT INTO "People" ("name", "age", "note") VALUES (?, ?, ?)', ['Alice', '30',
		'hello']) or {
		panic(err)
	}
	conn.exec('INSERT INTO "People" ("name", "age", "note") VALUES (?, ?, ?)', ['Bob', '25', '']) or {
		panic(err)
	}
	conn.exec_nullable('INSERT INTO "People" ("name", "age", "note") VALUES (?, ?, ?)', [
		'Carol',
		'40',
		'',
	], [false, false, true]) or { panic(err) }

	rows := conn.exec('SELECT "id", "name", "age", "note" FROM "People" WHERE "age" > ? ORDER BY "age" DESC', ['26']) or {
		panic(err)
	}
	assert rows.names == ['id', 'name', 'age', 'note']
	assert rows.vals.len == 2
	assert rows.vals[0] == ['3', 'Carol', '40', '']
	assert rows.nulls[0] == [false, false, false, true]
	assert rows.vals[1] == ['1', 'Alice', '30', 'hello']
	assert rows.nulls[1] == [false, false, false, false]
	assert conn.last_id() == 3

	empty_rows := conn.exec('SELECT "name" FROM "People" WHERE "age" > ?', ['100']) or {
		panic(err)
	}
	assert empty_rows.vals.len == 0
}

fn test_h2_rejects_integer_above_signed_long_range() ! {
	mut conn := h2.connect(':memory:')!
	defer {
		conn.close()
	}
	query := 'SELECT CAST(? AS BIGINT)'
	conn.exec_typed(query, ['9223372036854775808'], [false], [i64(1)]) or {
		assert err.msg().contains('invalid integer parameter')
		rows := conn.exec_typed(query, ['9223372036854775807'], [false], [i64(1)])!
		assert rows.vals == [['9223372036854775807']]
		return
	}
	assert false
}

fn test_h2_in_memory_connections_are_private() ! {
	mut first := h2.connect(':memory:')!
	defer { first.close() }
	first.exec('CREATE TABLE items (id INT)', [])!
	first.exec('INSERT INTO items VALUES (1)', [])!
	for path in ['', ':memory:'] {
		mut other := h2.connect(path)!
		defer { other.close() }
		other.exec('CREATE TABLE items (id INT)', [])!
		assert other.exec('SELECT id FROM items', [])!.vals.len == 0
	}
	assert first.exec('SELECT id FROM items', [])!.vals == [['1']]
}
