module main

import db.sqlite
import veb.auth

fn (mut app App) service_add_user(username string, password string) ! {
	user := User{
		username:      username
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
}
