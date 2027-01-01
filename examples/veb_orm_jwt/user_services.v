module main

import veb.auth

fn (mut app App) service_add_user(username string, password string) !User {
	user := User{
		username:      username
		password_hash: auth.hash_password(password)
		active:        true
	}
	sql app.db {
		insert user into User
	} or { return error(err.msg()) }

	users := sql app.db {
		select from User where username == username limit 1
	}!
	if users.len == 0 {
		return error('user not found after insert')
	}
	return users[0]
}

fn (mut app App) service_get_user_by_id(user_id int) !User {
	users := sql app.db {
		select from User where id == user_id
	}!
	if users.len == 0 {
		return error('user not found')
	}
	return users[0]
}

fn (mut app App) service_get_all_user() ![]User {
	results := sql app.db {
		select from User
	}!
	return results
}

fn (mut app App) service_get_by_username(username string) !User {
	results := sql app.db {
		select from User where username == username
	}!
	if results.len == 0 {
		return error('user not found')
	}
	return results[0]
}

fn (mut app App) service_drop_users() ! {
	sql app.db {
		drop table User
	}!
}
