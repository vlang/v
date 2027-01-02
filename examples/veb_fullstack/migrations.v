module main

import db.sqlite
import orm.migration

fn db_migrations() []migration.Migration[sqlite.DB] {
	return [
		migration.Migration[sqlite.DB]{
			version: '20260101000000_create_users_and_products'
			up:      fn (mut db sqlite.DB) ! {
				sql db {
					create table User
					create table Product
				}!
			}
			down:    fn (mut db sqlite.DB) ! {
				sql db {
					drop table Product
					drop table User
				}!
			}
		},
	]
}
