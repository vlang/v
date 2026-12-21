// vtest build: started_postgres?
import db.pg
import orm.schema

fn test_schema_snapshot_reads_pg_tables() {
	$if !network ? {
		eprintln('> Skipping test ${@FN}, since `-d network` is not passed.')
		return
	}
	mut db := pg.connect(
		host:     'localhost'
		user:     'postgres'
		password: '12345678'
		dbname:   'postgres'
	) or { panic(err) }
	defer {
		db.close() or {}
	}
	db.exec('DROP TABLE IF EXISTS schema_test_child')!
	db.exec('DROP TABLE IF EXISTS schema_test_parent')!
	db.exec('CREATE TABLE schema_test_parent (id SERIAL PRIMARY KEY, name TEXT NOT NULL UNIQUE)')!
	db.exec('CREATE TABLE schema_test_child (id SERIAL PRIMARY KEY, note VARCHAR(20), parent_id INTEGER REFERENCES schema_test_parent(id))')!
	defer {
		db.exec('DROP TABLE IF EXISTS schema_test_child') or {}
		db.exec('DROP TABLE IF EXISTS schema_test_parent') or {}
	}

	snapshot := db.schema_snapshot()!
	assert snapshot.dialect == .pg
	parent := snapshot.table('schema_test_parent') or { panic('schema_test_parent is missing') }
	id := parent.column('id') or { panic('id is missing') }
	assert id.is_primary
	assert !id.nullable
	name := parent.column('name') or { panic('name is missing') }
	assert name.is_unique
	assert !name.nullable
	child := snapshot.table('schema_test_child') or { panic('schema_test_child is missing') }
	note := child.column('note') or { panic('note is missing') }
	assert note.nullable
	assert note.sql_type == 'character varying'
	assert child.foreign_keys.len == 1
	assert child.foreign_keys[0].column == 'parent_id'
	assert child.foreign_keys[0].table == 'schema_test_parent'
	assert child.foreign_keys[0].ref_column == 'id'
}

fn test_schema_snapshot_round_trips_pg_text() {
	$if !network ? {
		return
	}
	mut db := pg.connect(
		host:     'localhost'
		user:     'postgres'
		password: '12345678'
		dbname:   'postgres'
	) or { panic(err) }
	defer {
		db.close() or {}
	}
	snapshot := db.schema_snapshot()!
	decoded := schema.decode(snapshot.encode())!
	assert decoded.dialect == .pg
	assert decoded.table_names() == snapshot.table_names()
}
