import db.sqlite
import orm.schema

fn test_schema_snapshot_reads_tables_columns_and_keys() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('CREATE TABLE Role (id INTEGER PRIMARY KEY, name TEXT NOT NULL UNIQUE)')!
	db.exec("CREATE TABLE User (id INTEGER PRIMARY KEY, name TEXT NOT NULL DEFAULT 'anon', age INTEGER, score REAL, role_id INTEGER, FOREIGN KEY (role_id) REFERENCES Role(id))")!

	snapshot := db.schema_snapshot()!
	assert snapshot.dialect == .sqlite
	assert snapshot.table_names() == ['Role', 'User']

	role := snapshot.table('Role') or { panic('Role is missing') }
	assert role.columns.len == 2
	assert role.columns[0].name == 'id'
	assert role.columns[0].is_primary
	assert !role.columns[0].nullable
	assert role.columns[1].name == 'name'
	assert role.columns[1].is_unique
	assert !role.columns[1].nullable

	user := snapshot.table('User') or { panic('User is missing') }
	id := user.column('id') or { panic('id is missing') }
	assert id.is_primary
	assert !id.nullable
	name := user.column('name') or { panic('name is missing') }
	assert name.default == "'anon'"
	assert !name.nullable
	age := user.column('age') or { panic('age is missing') }
	assert age.nullable
	assert age.sql_type == 'INTEGER'
	score := user.column('score') or { panic('score is missing') }
	assert score.sql_type == 'REAL'
	assert user.foreign_keys.len == 1
	assert user.foreign_keys[0].column == 'role_id'
	assert user.foreign_keys[0].table == 'Role'
	assert user.foreign_keys[0].ref_column == 'id'
}

fn test_schema_snapshot_resolves_implicit_foreign_key_target() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('CREATE TABLE Role (id INTEGER PRIMARY KEY)')!
	db.exec('CREATE TABLE User (id INTEGER PRIMARY KEY, role_id INTEGER REFERENCES Role)')!

	snapshot := db.schema_snapshot()!
	user := snapshot.table('User') or { panic('User is missing') }
	assert user.foreign_keys.len == 1
	assert user.foreign_keys[0].ref_column == 'id'
}

fn test_schema_snapshot_round_trips_through_text() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('CREATE TABLE Item (id INTEGER PRIMARY KEY, label TEXT)')!

	snapshot := db.schema_snapshot()!
	decoded := schema.decode(snapshot.encode())!
	assert decoded.dialect == .sqlite
	item := decoded.table('Item') or { panic('Item is missing') }
	assert item.columns.len == 2
}
