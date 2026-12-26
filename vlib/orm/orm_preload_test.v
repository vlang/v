import db.sqlite
import orm

struct PreloadLog {
mut:
	tables []string
}

struct PreloadCountingConnection {
	sqlite.DB
mut:
	log &PreloadLog
}

fn (mut db PreloadCountingConnection) select(config orm.SelectConfig, data orm.QueryData, where orm.QueryData) ![][]orm.Primitive {
	db.log.tables << config.table.name
	return db.DB.select(config, data, where)
}

@[table: 'orm_preload_parents']
struct PreloadParent {
	id    int @[primary; sql: serial]
	name  string
	child PreloadChild @[sql: 'child_id']
}

@[table: 'orm_preload_children']
struct PreloadChild {
	id   int @[primary; sql: serial]
	name string
	toys []PreloadToy @[fkey: 'child_id']
}

@[table: 'orm_preload_toys']
struct PreloadToy {
	id       int @[primary; sql: serial]
	child_id int
	name     string
}

fn new_preload_database() !sqlite.DB {
	mut db := sqlite.connect(':memory:')!
	sql db {
		create table PreloadParent
		create table PreloadChild
		create table PreloadToy
	}!
	child := PreloadChild{
		name: 'child'
	}
	child_id := sql db {
		insert child into PreloadChild
	}!
	toy := PreloadToy{
		child_id: child_id
		name:     'toy'
	}
	sql db {
		insert toy into PreloadToy
	}!
	db.exec("insert into orm_preload_parents (name, child_id) values ('parent', ${child_id})")!
	return db
}

fn test_singular_relation_is_joined_into_the_parent_query() {
	mut db := new_preload_database()!
	defer { db.close() or {} }
	mut log := &PreloadLog{}
	mut counted := PreloadCountingConnection{
		DB:  db
		log: log
	}
	rows := sql counted {
		select from PreloadParent
	}!
	assert rows.len == 1
	assert rows[0].child.name == 'child'
	assert rows[0].child.toys.len == 1
	// The child comes from the LEFT JOIN; only the grandchildren need a query.
	assert log.tables == ['orm_preload_parents', 'orm_preload_toys']
}

fn test_full_sql_plan_loads_related_rows_in_batches() {
	mut db := new_preload_database()!
	defer { db.close() or {} }
	rows := sql db {
		select from PreloadParent where id in (select id from PreloadChild)
	}!
	assert rows.len == 1
	assert rows[0].child.name == 'child'
	assert rows[0].child.toys.len == 1
	assert rows[0].child.toys[0].name == 'toy'
}

fn test_tenant_filter_keeps_related_queries_separate() {
	mut db := new_preload_database()!
	defer { db.close() or {} }
	orm.set_tenant_filter_enabled(true)
	defer { orm.set_tenant_filter_enabled(false) }
	mut log := &PreloadLog{}
	mut counted := PreloadCountingConnection{
		DB:  db
		log: log
	}
	rows := sql counted {
		select from PreloadParent
	}!
	assert rows.len == 1
	assert rows[0].child.name == 'child'
	assert log.tables == ['orm_preload_parents', 'orm_preload_children', 'orm_preload_toys']
}

fn test_unselected_lookup_key_skips_the_join() {
	mut db := new_preload_database()!
	defer { db.close() or {} }
	mut log := &PreloadLog{}
	mut counted := PreloadCountingConnection{
		DB:  db
		log: log
	}
	rows := sql counted {
		select name from PreloadParent
	}!
	assert rows.len == 1
	assert rows[0].name == 'parent'
	assert rows[0].child.name == ''
	assert log.tables == ['orm_preload_parents']
}

fn test_missing_and_shared_related_rows() {
	mut db := new_preload_database()!
	defer { db.close() or {} }
	// A second parent shares the child; a third has no related row.
	db.exec("insert into orm_preload_parents (name, child_id) values ('shared', 1)")!
	db.exec("insert into orm_preload_parents (name, child_id) values ('orphan', 99)")!
	mut log := &PreloadLog{}
	mut counted := PreloadCountingConnection{
		DB:  db
		log: log
	}
	rows := sql counted {
		select from PreloadParent order by id
	}!
	assert rows.len == 3
	assert rows[0].child.name == 'child'
	assert rows[1].child.name == 'child'
	assert rows[2].child.name == ''
	assert rows[2].child.id == 0
	// One joined query for all parents, plus one deduplicated toys query.
	assert log.tables == ['orm_preload_parents', 'orm_preload_toys']
}
