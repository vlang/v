import db.sqlite

@[table: 'information_schema"."tables']
pub struct Table {
	name   string @[sql: 'table_name']
	schema string @[sql: 'table_schema']
}

fn test_orm_table_type_name_collision() {
	mut db := sqlite.connect(':memory:')!
	tables := sql db {
		select from Table where schema == 'public'
	} or { []Table{} }
	assert tables.len == 0
	db.close()!
}

// ORM table and column names preserve decoded backslashes in SQL identifiers.
@[table: 'T\x5cnU']
struct OrmTableHazardItem {
	id int @[primary; sql: serial]
}

@[table: 'orm_column_hazard_items']
struct OrmColumnHazardItem {
	id    int    @[primary; sql: serial]
	value string @[sql: 'A\x5cnB']
}

fn test_orm_table_name_with_decoded_backslash() {
	mut db := sqlite.connect(':memory:') or { panic(err) }
	sql db {
		create table OrmTableHazardItem
	} or { panic(err) }
	rows := db.exec("select name from sqlite_master where type = 'table'") or { panic(err) }
	mut found := false
	for row in rows {
		if row.vals.len > 0 {
			found = true
			assert row.vals[0].bytes() == [u8(84), 92, 110, 85]
		}
	}
	assert found
}

fn test_orm_column_name_with_decoded_backslash() {
	mut db := sqlite.connect(':memory:') or { panic(err) }
	sql db {
		create table OrmColumnHazardItem
	} or { panic(err) }
	item := OrmColumnHazardItem{
		value: 'ok'
	}
	sql db {
		insert item into OrmColumnHazardItem
	} or { panic(err) }
	items := sql db {
		select from OrmColumnHazardItem where value == 'ok'
	} or { panic(err) }
	assert items.len == 1
	assert items[0].value == 'ok'

	columns := db.exec('pragma table_info(orm_column_hazard_items)') or { panic(err) }
	mut found := false
	for column in columns {
		if column.vals.len > 1 && column.vals[1].bytes() == [u8(65), 92, 110, 66] {
			found = true
		}
	}
	assert found
}
