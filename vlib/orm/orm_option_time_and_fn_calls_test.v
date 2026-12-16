// vtest retry: 3
import db.sqlite
import time

@[table: 'foos']
struct Foo {
	id         int @[primary; sql: serial]
	name       string
	created_at time.Time @[default: 'CURRENT_TIME']
	updated_at ?string   @[sql_type: 'TIMESTAMP']
	deleted_at ?time.Time
	children   []Child @[fkey: 'parent_id']
}

struct Child {
	id        int @[primary; sql: serial]
	parent_id int
	name      string
}

fn test_main() {
	mut db := sqlite.connect(':memory:') or { panic(err) }
	defer {
		db.close() or { panic(err) }
	}

	sql db {
		create table Foo
		create table Child
	}!
	foo := Foo{
		name:       'abc'
		created_at: time.now()
		// updated_at defaults to none
		// deleted_at defaults to none
		children:   [
			Child{
				name: 'abc'
			},
			Child{
				name: 'def'
			},
		]
	}

	sql db {
		insert foo into Foo
	}!

	data := sql db {
		select from Foo
	}![0]
	assert data.id == 1
	assert data.updated_at == none
	assert data.deleted_at == none
}

struct User {
	id   int @[primary; sql: serial]
	name string
	age  int
}

fn get_acceptable_age() int {
	return 21
}

fn test_fn_calls() {
	mut db := sqlite.connect(':memory:') or { panic(err) }

	sql db {
		create table User
	}!

	first_user := User{
		name: 'first'
		age:  25
	}

	second_user := User{
		name: 'second'
		age:  14
	}

	sql db {
		insert first_user into User
		insert second_user into User
	}!

	users_with_acceptable_age := sql db {
		select from User where age >= get_acceptable_age()
	}!

	assert users_with_acceptable_age.len == 1
	assert users_with_acceptable_age.first().name == 'first'

	users_with_non_acceptable_age := sql db {
		select from User where age < get_acceptable_age()
	}!

	assert users_with_non_acceptable_age.len == 1
	assert users_with_non_acceptable_age.first().name == 'second'
}
