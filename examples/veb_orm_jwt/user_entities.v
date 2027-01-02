module main

@[table: 'users']
struct User {
mut:
	id       int    @[primary; sql: serial]
	username string @[required; sql_type: 'TEXT'; unique]
	// Random value that identifies the user in tokens. SQLite can give the id of
	// a deleted user to a new one, so an id in an old token could match both.
	subject       string @[required; sql_type: 'TEXT'; json: '-']
	password_hash string @[required; sql_type: 'TEXT'; json: '-']
	created_at    string @[default: 'CURRENT_TIMESTAMP']
	updated_at    string @[default: 'CURRENT_TIMESTAMP']
	active        bool
}
