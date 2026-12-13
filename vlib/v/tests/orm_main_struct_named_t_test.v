// A program type named `T` must not make the `T` of `orm.QueryBuilder[T]`
// concrete: the builder methods for `Item` were not specialized, and the
// generated C called undeclared `orm__QueryBuilder_Item__...` functions.
import db.sqlite

struct T {
	x int
}

struct Item {
	id   int @[primary; sql: serial]
	name string
}

fn test_orm_with_main_struct_named_t() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table Item
	}!
	item := Item{
		name: 'first'
	}
	sql db {
		insert item into Item
	}!
	rows := sql db {
		select from Item where name == 'first'
	}!
	assert rows.len == 1
	assert rows[0].name == 'first'
	assert T{
		x: 3
	}.x == 3
}
