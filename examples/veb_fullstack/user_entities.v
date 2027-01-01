module main

@[table: 'users']
pub struct User {
pub mut:
	id            int    @[primary; sql: serial]
	username      string @[sql_type: 'TEXT'; unique]
	password_hash string @[sql_type: 'TEXT'; json: '-']
	active        bool
	products      []Product @[fkey: 'user_id']
}
