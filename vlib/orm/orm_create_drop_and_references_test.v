// vtest retry: 3
import db.sqlite

struct Parent {
	id       int     @[primary; sql: serial]
	children []Child @[fkey: 'parent_id']
	notes    []Note  @[fkey: 'owner_id']
}

struct Child {
mut:
	id        int @[primary; sql: serial]
	parent_id int
}

struct Note {
mut:
	id       int @[primary; sql: serial]
	owner_id int
}

struct Entity {
	name        string @[primary]
	description string
}

fn test_create_without_id_field() {
	db := sqlite.connect(':memory:')!

	sql db {
		create table Entity
	}!

	first := Entity{
		name:        'First'
		description: 'Such wow! No `id` field'
	}
	second := Entity{
		name:        'Second'
		description: 'Such wow! No `id` field again'
	}

	sql db {
		insert first into Entity
		insert second into Entity
	}!

	entities := sql db {
		select from Entity
	}!

	assert entities.len == 2

	first_entity := sql db {
		select from Entity where name == 'First'
	}!

	assert first_entity.first().name == 'First'

	second_entity := sql db {
		select from Entity where name == 'Second'
	}!

	assert second_entity.first().name == 'Second'
}

fn test_create_only_one_table() {
	mut db := sqlite.connect(':memory:')!

	sql db {
		create table Parent
	}!

	mut is_child_created := true
	mut is_note_created := true

	_ := sql db {
		select count from Child
	} or {
		is_child_created = false
		0
	}

	_ := sql db {
		select count from Note
	} or {
		is_note_created = false
		0
	}

	assert is_child_created == false
	assert is_note_created == false
}

fn test_drop_only_one_table() {
	mut db := sqlite.connect(':memory:')!

	sql db {
		create table Parent
	}!
	sql db {
		create table Child
	}!
	sql db {
		create table Note
	}!

	mut is_parent_dropped := false
	mut is_child_dropped := false
	mut is_note_dropped := false

	sql db {
		drop table Parent
	}!

	_ := sql db {
		select count from Parent
	} or {
		is_parent_dropped = true
		0
	}

	_ := sql db {
		select count from Child
	} or {
		is_child_dropped = true
		0
	}

	_ := sql db {
		select count from Note
	} or {
		is_note_dropped = true
		0
	}

	assert is_parent_dropped
	assert is_child_dropped == false
	assert is_note_dropped == false
}

struct Boat {
	id          int @[primary; sql: serial]
	color_id    int @[references]
	another1_id int @[references: 'size']
	another2_id int @[references: 'size(secondary_id)']
}

struct Color {
	id  int @[primary; sql: serial]
	hex string
}

struct Size {
	id           int @[primary; sql: serial]
	secondary_id int
}

fn test_references_constraint() {
	db := sqlite.connect(':memory:') or { panic(err) }

	sql db {
		create table Boat
		create table Color
		create table Size
	} or { panic(err) }

	// this pragma returns a row for each foreign key constraint on a table
	pragma_result := db.exec('pragma foreign_key_list(boat)') or { panic('nope') }

	assert pragma_result.len == 3
}

struct Member {
	id   int @[primary; sql: serial]
	name string
}

struct Team {
	id        int @[primary; sql: serial]
	name      string
	member_id int @[references: 'Member(id)']
}

fn test_omitted_references_field_inserts_null() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('PRAGMA foreign_keys=ON')!

	sql db {
		create table Member
		create table Team
	}!

	team := Team{
		name: 'unassigned'
	}

	sql db {
		insert team into Team
	}!

	rows := db.exec('select member_id from Team where id = 1')!
	assert rows.len == 1
	assert rows[0].vals[0] == ''

	invalid_team := Team{
		name:      'invalid'
		member_id: 0
	}

	mut failed := false
	sql db {
		insert invalid_team into Team
	} or { failed = true }
	assert failed
}

struct IndexedItem {
	id    int    @[primary]
	email string @[index]
}

fn test_repeated_create_table_installs_index_once() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	for _ in 0 .. 2 {
		sql db {
			create table IndexedItem
		}!
		rows := db.exec("select name from sqlite_master where type='index'")!
		assert rows.len == 1
		assert rows[0].vals[0].starts_with('idx_')
	}
}
