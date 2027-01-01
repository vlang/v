module main

import crypto.rand
import db.sqlite
import veb.auth

fn (mut app App) service_add_user(username string, password string) !User {
	user := User{
		username:      username
		subject:       rand.bytes(16)!.hex()
		password_hash: auth.hash_password(password)
		active:        true
	}
	sql app.db {
		insert user into User
	} or {
		// The unique username is the only constraint that an insert can violate.
		// Checking for it here is also correct for concurrent registrations.
		if err.code() == int(sqlite.Result.constraint) {
			return http_error(.conflict, 'username is already taken')
		}
		return err
	}
	return app.service_get_by_username(username)
}

fn (mut app App) service_get_user_by_id(user_id int) !User {
	users := sql app.db {
		select from User where id == user_id
	}!
	return users[0] or { return http_error(.not_found, 'user not found') }
}

fn (mut app App) service_get_all_user() ![]User {
	return sql app.db {
		select from User
	}!
}

fn (mut app App) service_get_by_username(username string) !User {
	users := sql app.db {
		select from User where username == username
	}!
	return users[0] or { return http_error(.not_found, 'user not found') }
}

fn (mut app App) service_delete_user(user User) ! {
	// Like in tokens, use the subject: the id may already belong to a new user.
	sql app.db {
		delete from User where subject == user.subject
	}!
}
