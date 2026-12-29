module auth

import db.sqlite

fn test_lookup_token_distinguishes_missing_tokens_from_database_errors() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	mut app := new(db)
	value := app.add_token(42)!
	token, found := app.lookup_token(value)!
	assert found
	assert token.user_id == 42
	assert token.value == value
	assert app.find_token(value)? == token

	_, missing_found := app.lookup_token('missing')!
	assert !missing_found
	assert app.find_token('missing') == none

	sql db {
		drop table Token
	}!
	app.lookup_token(value) or {
		assert app.find_token(value) == none
		return
	}
	assert false, 'a query against a missing table must fail'
}
