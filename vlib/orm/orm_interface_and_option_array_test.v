// vtest retry: 3
import db.sqlite
import orm

struct User {
	id   int @[primary; sql: serial]
	name string
}

fn test_orm_interface() {
	sqlite_db := sqlite.connect(':memory:') or { panic(err) }
	db := orm.Connection(sqlite_db)

	sql db {
		create table User
	}!

	user := User{
		name: 'test'
	}

	sql db {
		insert user into User
	}!

	users := sql db {
		select from User
	}!

	assert users.len == 1
	assert users.first().name == user.name
}

struct Member {
	id       int      @[primary]
	children ?[]Child @[fkey: parent_id]
}

struct Child {
	id        int @[primary]
	parent_id int
}

fn test_main() {
	mut db := sqlite.connect(':memory:') or { panic(err) }
	defer {
		db.close() or { panic(err) }
	}
	sql db {
		create table Member
	} or { println(err) }
	sql db {
		create table Child
	} or { println(err) }
	new_member := Member{
		id:       1
		children: [Child{
			id:        1
			parent_id: 1
		}, Child{
			id:        2
			parent_id: 1
		}]
	}
	sql db {
		insert new_member into Member
	}!

	rows := sql db {
		select from Member
	}!

	assert rows[0].children?.len == 2
	assert rows[0].children?[0].id == 1
	assert rows[0].children?[1].id == 2
}
