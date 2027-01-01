module main

import crypto.rand
import db.sqlite
import orm.migration
import os
import veb
import veb.request_id

const http_port = 8081

pub struct Context {
	veb.Context
	request_id.RequestIdContext
}

struct App {
	veb.Middleware[Context]
pub mut:
	db         sqlite.DB
	jwt_secret string
}

fn main() {
	// Keep database paths stable for `v run .`.
	os.chdir(os.dir(@FILE))!
	// In production, set JWT_SECRET to a long random value, for example
	// `openssl rand -hex 32`.
	mut secret := os.getenv('JWT_SECRET')
	if secret == '' {
		eprintln('warning: JWT_SECRET is not set, using a random secret: all tokens stop working on restart')
		secret = rand.bytes(32)!.hex()
	}
	mut db := sqlite.connect('app.db')!
	migration.up(mut db, db_migrations()) or { panic(err) }

	mut app := &App{
		db:         db
		jwt_secret: secret
	}
	app.use(request_id.middleware[Context](request_id.Config{}))
	access_log := veb.access_log[Context]()
	app.use(access_log.stamp())
	app.use(access_log.finish())

	veb.run[App, Context](mut app, http_port)
}

@['/'; get]
pub fn (mut app App) ping(mut ctx Context) veb.Result {
	return ctx.text('ping')
}
