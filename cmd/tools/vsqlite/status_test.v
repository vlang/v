module main

import os

const sqlite_cmd = [@VEXE, '-no-prod-options', 'sqlite', ':memory:']

fn test_sqlite_dot_command_exit_status() {
	missing := 'vsqlite-missing-${os.getpid()}/file'
	for cmd in ['.import ${missing} t', '.unknown', '.read ${missing}', '.dump ${missing}',
		'.backup ${missing}', '.headers invalid', '.explain select * from missing'] {
		result := os.exec([...sqlite_cmd, cmd])
		assert result.exit_code == 1, '${cmd}: ${result.output}'
		assert result.output.trim_space() != '', cmd
	}
	for cmd in ['.tables', '.mode', '.dump'] {
		result := os.exec([...sqlite_cmd, cmd])
		assert result.exit_code == 0, '${cmd}: ${result.output}'
	}
}

fn test_sqlite_statement_exit_status() {
	ok := os.exec([...sqlite_cmd, 'select 1'])
	assert ok.exit_code == 0, ok.output
	failed := os.exec([...sqlite_cmd, 'insert into missing values (1)'])
	assert failed.output.contains('no such table: missing'), failed.output
	assert failed.exit_code == 1, failed.output
}

fn test_sqlite_script_remembers_failure_and_continues() ! {
	path := os.join_path(os.vtmp_dir(), 'vsqlite-status-${os.getpid()}.sql')
	os.write_file(path, "select * from missing; select 'after_error';")!
	defer { os.rm(path) or {} }
	failed := os.exec([...sqlite_cmd, '-f', path])
	assert failed.output.contains('no such table: missing'), failed.output
	assert failed.output.contains('after_error'), failed.output
	assert failed.exit_code == 1, failed.output
	os.write_file(path, 'create table t(id); insert into t values (1);')!
	ok := os.exec([...sqlite_cmd, '-f', path])
	assert ok.exit_code == 0, ok.output
}
