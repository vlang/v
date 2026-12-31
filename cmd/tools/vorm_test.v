import os
import time
import db.sqlite

const orm_tool_model = "import db.sqlite
struct User {
	id   int    @[primary; sql: serial]
	name string
	age  int
}
fn main() {
	db := sqlite.connect(':memory:')!
	sql db {
		select from User where name == 'x'
	} or {}
}
"

fn orm_tool_dir() !string {
	dir := os.join_path(os.vtmp_dir(), 'vorm_tool_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(dir)!
	return dir
}

fn test_vorm_rejects_missing_sqlite_database() ! {
	dir := orm_tool_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
	db_path := os.join_path(dir, 'missing.db')
	for command in ['dump', 'check'] {
		result := os.exec([@VEXE, '-no-prod-options', 'orm', command, '--sqlite', db_path])
		assert result.exit_code == 1, result.output
		assert result.output.contains('missing.db'), result.output
		assert result.output.contains('does not exist'), result.output
		assert !os.exists(db_path)
	}
}

fn test_vorm_dump_and_check() ! {
	dir := orm_tool_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
	db_path := os.join_path(dir, 'app.db')
	mut db := sqlite.connect(db_path)!
	db.exec('CREATE TABLE user (id INTEGER PRIMARY KEY, name TEXT NOT NULL, age INTEGER NOT NULL)')!
	db.close()!
	model_path := os.join_path(dir, 'main.v')
	os.write_file(model_path, orm_tool_model)!
	snapshot := os.join_path(dir, 'schema.txt')

	orm_cmd := [@VEXE, '-no-prod-options', 'orm']
	dump_result := os.exec([...orm_cmd, 'dump', '--sqlite', db_path, '-o', snapshot])
	assert dump_result.exit_code == 0, dump_result.output
	assert os.exists(snapshot)

	check_result := os.exec([...orm_cmd, 'check', '--sqlite', db_path, '-check', model_path])
	assert check_result.exit_code == 0, check_result.output

	check_file_result := os.exec([...orm_cmd, 'check', '-orm-schema', snapshot, '-check', model_path])
	assert check_file_result.exit_code == 0, check_file_result.output

	text := os.read_file(snapshot)!
	os.write_file(snapshot, text.replace('column\tuser\tage\tINTEGER\t0\t0\t0\t\n', ''))!
	broken_result := os.exec([...orm_cmd, 'check', '-orm-schema', snapshot, '-check', model_path])
	assert broken_result.exit_code != 0
	assert broken_result.output.contains('column `user.age`')
}
