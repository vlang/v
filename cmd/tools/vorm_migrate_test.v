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

// write_migration adds a migration file with an empty `up` and `down`.
fn write_migration(migrations_dir string, stem string) ! {
	os.write_file(os.join_path(migrations_dir, '${stem}.v'), 'module migrations

import orm.migration

pub fn migration_${stem}[T]() migration.Migration[T] {
	return migration.Migration[T]{
		version: \'${stem}\'
		up:      fn [T](mut db T) ! {}
		down:    fn [T](mut db T) ! {}
	}
}
')!
}

fn test_vorm_migrate_rejects_names_v_would_not_always_compile() ! {
	dir := migrate_test_project()!
	defer {
		os.rmdir_all(dir) or {}
	}
	migrations_dir := os.join_path(dir, 'db', 'migrations')
	rejected := ['add_test', 'test', 'add_linux', 'linux', 'add_windows', 'add_nix', 'add_macos',
		'add_darwin', 'add_bsd', 'add_freebsd', 'add_openbsd', 'add_netbsd', 'add_dragonfly',
		'add_solaris', 'add_android', 'add_termux', 'add_android_outside_termux', 'add_ios', 'add_qnx',
		'add_haiku', 'add_serenity', 'add_vinix', 'add_wasm32_emscripten', 'add_amd64', 'add_arm64',
		'add_x86', 'add_rv64', 'add_wasm32', 'x_d_foo', 'x_notd_foo', 'd_foo', 'notd_foo', 'add_d_',
		'AddUsers', 'add_Users', '']
	for name in rejected {
		res := run_vorm_migrate(dir, ['create', name])
		assert res.exit_code == 1, '${name}: ${res.output}'
		assert res.output.contains('invalid migration name `${name}`'), res.output
		assert !os.exists(os.join_path(dir, 'db')), name
	}

	// Files that already have such a name are reported, not skipped or listed.
	os.mkdir_all(migrations_dir)!
	os.write_file(os.join_path(dir, 'db', 'migrate.vsh'), migrate_test_hook)!
	for name in ['add_test', 'add_windows', 'add_linux', 'x_d_foo', 'AddUsers', 'helpers.c'] {
		file := '20240101000000_${name}.v'
		write_migration(migrations_dir, '20240101000000_${name}')!
		for args in [['status'], ['create', 'next']] {
			res := run_vorm_migrate(dir, args)
			assert res.exit_code == 1, '${file}: ${res.output}'
			assert res.output.contains('migration file `${file}`: invalid migration name `${name}`'), res.output
			assert os.ls(migrations_dir)! == [file]
		}
		os.rm(os.join_path(migrations_dir, file))!
	}
}

fn test_vorm_migrate_accepted_names_are_registered_in_creation_order() ! {
	dir := migrate_test_project()!
	defer {
		os.rmdir_all(dir) or {}
	}
	migrations_dir := os.join_path(dir, 'db', 'migrations')
	// The names sort against the creation order, so only the versions can keep it.
	names := ['z_users', 'registry', 'fix_js', 'fix_c', 'add_users_', 'add_native', 'add_default',
		'a_posts_fk', 'a__b', '_lead', '2nd']
	for name in names {
		res := run_vorm_migrate(dir, ['create', name])
		assert res.exit_code == 0, res.output
	}
	mut stems := os.ls(migrations_dir)!.filter(it != 'registry.v').map(it.trim_string_right('.v'))
	stems.sort()
	assert stems.map(it.all_after_first('_')) == names
	for stem in stems {
		version := stem.all_before('_')
		assert version.len == 14, stem
		time.parse_format(version, 'YYYYMMDDHHmmss')!
	}
	os.write_file(os.join_path(dir, 'db', 'migrate.vsh'), migrate_test_hook)!
	status := run_vorm_migrate(dir, ['status'])
	assert status.exit_code == 0, status.output
	assert status.output.trim_space().split_into_lines() == stems.map('${it} false')
}

fn test_vorm_migrate_version_follows_the_latest_migration() ! {
	dir := migrate_test_project()!
	defer {
		os.rmdir_all(dir) or {}
	}
	migrations_dir := os.join_path(dir, 'db', 'migrations')
	os.mkdir_all(migrations_dir)!
	write_migration(migrations_dir, '001_first')!
	write_migration(migrations_dir, '29991231235959_future')!
	created := run_vorm_migrate(dir, ['create', 'a_next'])
	assert created.exit_code == 0, created.output
	assert created.output.contains('created db/migrations/30000101000000_a_next.v'), created.output

	// No timestamp can follow this version, so nothing is written.
	write_migration(migrations_dir, '99999999999999_last')!
	before := os.ls(migrations_dir)!.sorted()
	refused := run_vorm_migrate(dir, ['create', 'never'])
	assert refused.exit_code == 1, refused.output
	assert refused.output.contains('`99999999999999_last` sorts after the new one'), refused.output
	assert os.ls(migrations_dir)!.sorted() == before
}

fn test_vorm_migrate_preserves_a_hand_written_registry() ! {
	dir := migrate_test_project()!
	defer {
		os.rmdir_all(dir) or {}
	}
	migrations_dir := os.join_path(dir, 'db', 'migrations')
	os.mkdir_all(migrations_dir)!
	os.write_file(os.join_path(dir, 'db', 'migrate.vsh'), migrate_test_hook)!
	registry := os.join_path(migrations_dir, 'registry.v')
	text := 'module migrations\n\n// written by hand\n'
	os.write_file(registry, text)!
	for args in [['create', 'add_users'], ['up'], ['status'], ['down']] {
		res := run_vorm_migrate(dir, args)
		assert res.exit_code == 1, res.output
		assert res.output.contains('was not generated by `v orm migrate`'), res.output
		assert os.read_file(registry)! == text
		assert os.ls(migrations_dir)! == ['registry.v']
	}
}

fn test_vorm_migrate_sql_dsl_with_models_module_and_helper_files() ! {
	dir := migrate_test_project()!
	defer {
		os.rmdir_all(dir) or {}
	}
	migrations_dir := os.join_path(dir, 'db', 'migrations')
	os.mkdir_all(migrations_dir)!
	os.mkdir_all(os.join_path(dir, 'models'))!
	os.write_file(os.join_path(dir, 'models', 'models.v'), 'module models

pub struct User {
pub:
	id   int @[primary; sql: serial]
	name string
}
')!
	os.write_file(os.join_path(migrations_dir, 'helpers.v'), "module migrations

fn first_user_name() string {
	return 'Ada'
}
")!
	os.write_file(os.join_path(migrations_dir, 'helpers.c.v'), 'module migrations\n')!
	created := run_vorm_migrate(dir, ['create', 'create_users'])
	assert created.exit_code == 0, created.output
	stem := created.output.all_after('created db/migrations/').all_before('.v')
	path := os.join_path(migrations_dir, '${stem}.v')
	mut text := os.read_file(path)!
	text = text.replace('import orm.migration\n', 'import orm.migration\nimport models\n')
	text = text.replace('// Apply the schema change with `sql db { ... }!` or `db.execute(...)!`.',
		'user := models.User{
				name: first_user_name()
			}
			sql db {
				create table models.User
				insert user into models.User
			}!')
	text = text.replace('// Revert the schema change.', 'sql db {
				drop table models.User
			}!')
	os.write_file(path, text)!
	os.write_file(os.join_path(dir, 'db', 'migrate.vsh'), migrate_test_hook)!

	up := run_vorm_migrate(dir, ['up'])
	assert up.exit_code == 0, up.output
	assert up.output.contains('applied 1'), up.output
	registry := os.read_file(os.join_path(migrations_dir, 'registry.v'))!
	assert registry.contains('\treturn [\n\t\tmigration_${stem}[T](),\n\t]\n'), registry
	mut db := sqlite.connect(os.join_path(dir, 'app.db'))!
	defer {
		db.close() or {}
	}
	rows := db.exec('SELECT name FROM User')!
	assert rows.len == 1
	assert rows[0].vals[0] == 'Ada'

	down := run_vorm_migrate(dir, ['down'])
	assert down.exit_code == 0, down.output
	assert down.output.contains('reverted 1'), down.output
	assert db.exec("SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'User'")!.len == 0
}
