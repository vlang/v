import os
import time
import db.sqlite

fn migrate_test_project() !string {
	dir := os.join_path(os.vtmp_dir(), 'vorm_migrate_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'v.mod'), "Module {\n\tname: 'vorm_migrate_test'\n}\n")!
	return dir
}

fn run_vorm_migrate(dir string, args []string) os.Result {
	old_wd := os.getwd()
	os.chdir(dir) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
	}
	mut command := [@VEXE, '-no-prod-options', 'orm', 'migrate']
	command << args
	return os.exec(command)
}

const migrate_test_hook = "import os
import db.sqlite
import orm.migration
import db.migrations

mut db := sqlite.connect('app.db')!
all := migrations.all[sqlite.DB]()
match os.args[1] {
	'up' {
		ran := migration.up(mut db, all)!
		println('applied \${ran}')
	}
	'down' {
		steps := if os.args.len > 2 { os.args[2].int() } else { 1 }
		ran := migration.down(mut db, all, steps)!
		println('reverted \${ran}')
	}
	'status' {
		for s in migration.status(mut db, all)! {
			println('\${s.version} \${s.applied}')
		}
	}
	else {
		eprintln('unknown command \${os.args[1]}')
		exit(2)
	}
}
"

fn test_vorm_migrate_create_up_status_down() ! {
	dir := migrate_test_project()!
	defer {
		os.rmdir_all(dir) or {}
	}
	created := run_vorm_migrate(dir, ['create', 'create_users'])
	assert created.exit_code == 0, created.output
	assert created.output.contains('created db/migrations/'), created.output
	assert created.output.contains('_create_users.v'), created.output
	assert created.output.contains('updated db/migrations/registry.v'), created.output

	migrations_dir := os.join_path(dir, 'db', 'migrations')
	files := os.ls(migrations_dir)!
	mut migration_file := ''
	for file in files {
		if file.ends_with('_create_users.v') {
			migration_file = file
		}
	}
	assert migration_file != '', files.str()
	stem := migration_file[..migration_file.len - 2]
	migration_path := os.join_path(migrations_dir, migration_file)
	mut migration_text := os.read_file(migration_path)!
	assert migration_text.contains('pub fn migration_${stem}[T]() migration.Migration[T]')
	assert migration_text.contains("version: '${stem}'")
	migration_text = migration_text.replace('// Apply the schema change with `sql db { ... }!` or `db.execute(...)!`.',
		"db.execute('CREATE TABLE widgets (id INTEGER PRIMARY KEY)')!")
	migration_text = migration_text.replace('// Revert the schema change.',
		"db.execute('DROP TABLE widgets')!")
	os.write_file(migration_path, migration_text)!

	registry := os.read_file(os.join_path(migrations_dir, 'registry.v'))!
	assert registry.contains('migration_${stem}[T]()')

	os.write_file(os.join_path(dir, 'db', 'migrate.vsh'), migrate_test_hook)!

	up := run_vorm_migrate(dir, ['up'])
	assert up.exit_code == 0, up.output
	assert up.output.contains('applied 1'), up.output

	mut db := sqlite.connect(os.join_path(dir, 'app.db'))!
	defer {
		db.close() or {}
	}
	assert db.exec("SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'widgets'")!.len == 1
	journal := db.exec('SELECT version FROM schema_migrations')!
	assert journal.len == 1
	assert journal[0].vals[0] == stem

	status := run_vorm_migrate(dir, ['status'])
	assert status.exit_code == 0, status.output
	assert status.output.contains('${stem} true'), status.output

	down := run_vorm_migrate(dir, ['down', '1'])
	assert down.exit_code == 0, down.output
	assert down.output.contains('reverted 1'), down.output
	assert db.exec("SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'widgets'")!.len == 0

	status_after := run_vorm_migrate(dir, ['status'])
	assert status_after.exit_code == 0, status_after.output
	assert status_after.output.contains('${stem} false'), status_after.output
}

fn test_vorm_migrate_errors_and_help() ! {
	dir := migrate_test_project()!
	defer {
		os.rmdir_all(dir) or {}
	}
	help := run_vorm_migrate(dir, [])
	assert help.exit_code == 0, help.output
	assert help.output.contains('Usage: v orm migrate'), help.output

	missing_name := run_vorm_migrate(dir, ['create'])
	assert missing_name.exit_code == 2, missing_name.output
	assert missing_name.output.contains('expected one migration name'), missing_name.output

	bad_name := run_vorm_migrate(dir, ['create', 'bad-name'])
	assert bad_name.exit_code == 1, bad_name.output
	assert bad_name.output.contains('invalid migration name'), bad_name.output

	unknown := run_vorm_migrate(dir, ['bogus'])
	assert unknown.exit_code == 2, unknown.output
	assert unknown.output.contains('unknown command'), unknown.output

	run := run_vorm_migrate(dir, ['up'])
	assert run.exit_code == 1, run.output
	assert run.output.contains('missing `db/migrate.vsh`'), run.output

	os.mkdir_all(os.join_path(dir, 'db', 'migrations'))!
	os.write_file(os.join_path(dir, 'db', 'migrate.vsh'), migrate_test_hook)!
	empty := run_vorm_migrate(dir, ['up'])
	assert empty.exit_code == 0, empty.output
	assert empty.output.contains('applied 0'), empty.output
	registry := os.read_file(os.join_path(dir, 'db', 'migrations', 'registry.v'))!
	assert registry.contains('return []migration.Migration[T]{}'), registry
}
