// vtest retry: 3
import db.sqlite

struct Account {
	id   int @[primary; sql: serial]
	name string
}

struct Note {
	id      int @[primary; sql: serial]
	content string
}

fn test_catch_table_is_not_created() {
	mut db := sqlite.connect(':memory:')!

	mut is_inserted := true

	account := Account{}

	sql db {
		insert account into Account
	} or { is_inserted = false }

	assert !is_inserted
}

fn test_catch_one_of_queries() {
	mut db := sqlite.connect(':memory:')!

	sql db {
		create table Account
	}!

	account := Account{}

	sql db {
		insert account into Account
	}!

	mut are_updated := true

	sql db {
		update Account set name = 'test' where id == 1
		update Note set content = 'test' where id == 1
	} or { are_updated = false }

	assert !are_updated
}

fn test_print_results() {
	mut db := sqlite.connect(':memory:')!

	sql db {
		create table Account
	}!

	account := Account{}

	sql db {
		insert account into Account
	}!

	i := sql db {
		insert account into Account
	}!

	println(i)

	count := sql db {
		select count from Account
	}!

	println(count)

	user := sql db {
		select from Account
	}!.first()

	println(user)

	users := sql db {
		select from Account
	}!

	println(users)

	assert true
}

struct User {
	id   int @[primary; sql: serial]
	name string
}

fn test_string_interpolation() {
	mut db := sqlite.connect(':memory:') or { panic(err) }

	sql db {
		create table User
	}!

	user_suffix := '_user'

	first_user := User{
		name: 'first${user_suffix}'
	}

	second_user := User{
		name: 'second${user_suffix}'
	}

	sql db {
		insert first_user into User
		insert second_user into User
	}!

	users := sql db {
		select from User where name == 'first${user_suffix}'
	}!

	assert users.len == 1
	assert users.first().name == 'first${user_suffix}'
}
