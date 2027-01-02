// vtest retry: 3
import db.sqlite

struct User {
	id   int @[primary; sql: serial]
	name string
}

fn db_with(name string) !sqlite.DB {
	mut db := sqlite.connect(':memory:')!
	user := User{
		name: name
	}
	sql db {
		create table User
		insert user into User
	}!
	return db
}

fn name_in(db sqlite.DB) !string {
	return sql db {
		select from User
	}!.first().name
}

fn test_words_and_punctuation_stay_in_the_text() {
	mut db := db_with('salt and pepper')!
	assert sql db {
		select count from User where name == 'salt and pepper' && id == 1
	}! == 1
	assert sql db {
		select count from User where name like '%t and p%'
	}! == 1
	sql db {
		update User set name = 'mail  from [me], {where} id limit 1' where name == "salt and pepper"
	}!
	assert name_in(db)! == 'mail  from [me], {where} id limit 1'
	sql db {
		update User set name = '' where id == 1
	}!
	assert name_in(db)! == ''
}

fn test_words_in_a_dynamic_query() {
	mut db := db_with('salt and pepper')!
	query := {
		if true {
			name == 'salt and pepper'
		}
	}
	assert sql db {
		dynamic select from User where query
	}!.len == 1
}

fn test_escapes() {
	mut db := db_with('it\'s "\\n"')!
	assert sql db {
		select count from User where name == 'it\'s "\\n"'
	}! == 1
	sql db {
		update User set name = 'a\tb\nc\x41\$' where id == 1
	}!
	assert name_in(db)! == 'a\tb\nc\x41\$'
}

fn test_raw_strings() {
	mut db := db_with(r'a\tb ${c}')!
	assert sql db {
		select count from User where name == r'a\tb ${c}'
	}! == 1
	sql db {
		update User set name = r"it's \n" where id == 1
	}!
	assert name_in(db)! == r"it's \n"
}

fn greet(name string) string {
	return 'dear ${name}'
}

struct Person {
	name  string
	age   int
	names []string
}

fn test_interpolated_values() {
	mut db := db_with('dear ada')!
	person := Person{
		name:  'ada'
		age:   36
		names: ['bob', 'eve']
	}
	a, b := 2, 3
	assert sql db {
		select count from User where name == 'dear ${person.name}'
	}! == 1
	assert sql db {
		select count from User where name == '${greet('ada')}'
	}! == 1
	assert sql db {
		select count from User where name == '${greet('${person.name}')}'
	}! == 1
	sql db {
		update User set name = '${person.names[1]}, ${person.age} ${a * b + a} \$ ${person.name.len} ${a == b}' where id == 1
	}!
	assert name_in(db)! == 'eve, 36 8 \$ 3 false'
}

fn test_added_strings() {
	mut db := db_with('dear ada!')!
	who := 'ada'
	assert sql db {
		select count from User where name == 'dear ' + who + '!'
	}! == 1
	sql db {
		update User set name = 'a' + 'b' where id == 1
	}!
	assert name_in(db)! == 'ab'
}

fn count_in[T](db sqlite.DB) !int {
	return sql db {
		select count from T where name == 'T, T [T]'
	}!
}

fn test_text_with_the_name_of_a_type_parameter() {
	db := db_with('T, T [T]')!
	assert count_in[User](db)! == 1
}
