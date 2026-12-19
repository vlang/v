## Description

`orm.migration` runs versioned database migrations against any connection
type `T` that provides `execute(query string) ![]orm.Row` (the ORM database
drivers do).

- `Migration[T]{version, up, down}` describes one migration; `up` and `down`
  receive the connection and perform the schema change.
- `up(db, migrations) !int` applies pending migrations in version order and
  returns how many ran.
- `down(db, migrations, steps) !int` rolls back up to `steps` applied
  migrations.
- `status(db, migrations) ![]MigrationStatus` reports every version together
  with its `applied` flag.

```v
import orm
import orm.migration

struct MemoryDB {}

fn (mut db MemoryDB) execute(_ string) ![]orm.Row {
	return []orm.Row{}
}

fn main() {
	mut db := MemoryDB{}
	migrations := [
		migration.Migration[MemoryDB]{
			version: '001_create_users'
			up:      fn (mut db MemoryDB) ! {}
			down:    fn (mut db MemoryDB) ! {}
		},
	]
	ran := migration.up(mut db, migrations) or { panic(err) }
	assert ran == 1
	states := migration.status(mut db, migrations) or { panic(err) }
	assert states.len == 1
}
