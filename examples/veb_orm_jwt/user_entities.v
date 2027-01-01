module main

@[table: 'users']
struct User {
mut:
	id            int    @[primary; sql: serial]
	username      string @[required; sql_type: 'TEXT'; unique]
	password_hash string @[required; sql_type: 'TEXT'; json: '-']
	created_at    string @[default: 'CURRENT_TIMESTAMP']
	updated_at    string @[default: 'CURRENT_TIMESTAMP']
	deleted_at    string @[default: 'CURRENT_TIMESTAMP']
	active        bool
}
