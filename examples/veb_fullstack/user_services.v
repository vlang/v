module main

import veb.auth

fn (mut app App) service_add_user(username string, password string) ! {
	user := User{
		username:      username
		password_hash: auth.hash_password(password)
		active:        true
	}
	sql app.db {
		insert user into User
	} or { return error(err.msg()) }
}

fn (mut app App) service_get_all_user() ![]User {
	results := sql app.db {
		select from User
	}!
	return results
}

fn (mut app App) service_get_user(id int) !User {
	results := sql app.db {
		select from User where id == id
	}!
	if results.len == 0 {
		return error('user not found')
	}
	return results[0]
}
