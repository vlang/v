import os

fn test_orm_preserves_main_connection_table_type() {
	dir := os.join_path(os.vtmp_dir(), 'orm_main_connection_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	input := os.join_path(dir, 'main.v')
	binary := os.join_path(dir, 'program' + $if windows { '.exe' } $else { '' })
	// Compile a separate program so test batching cannot rename Connection.
	os.write_file(input, 'import db.sqlite
import orm

struct Connection {
	id   int @[primary; sql: serial]
	name string
}

fn main() {
	mut db := sqlite.connect(":memory:")!
	defer { db.close() or {} }
	sql db {
		create table Connection
	}!
	record := Connection{name: "first"}
	sql db {
		insert record into Connection
	}!
	rows := sql db {
		select from Connection
	}!
	assert rows.len == 1
	assert rows[0].id == 1
	assert rows[0].name == "first"
	direct := orm.new_query[Connection](db).query()!
	assert direct.len == 1
	assert direct[0].id == 1
	assert direct[0].name == "first"
	println("ok")
}
')!
	// Check compiler diagnostics separately from the program's exact output.
	mut args := ['-nocache']
	// The sanitize-memory-linux shards put an instrumented SQLite on the
	// pkg-config path, so the program needs the MemorySanitizer runtime at its
	// final link. vtest-self removes VFLAGS before running each test. The
	// instrumented-compiler shards share the job name but link the system
	// SQLite, which MemorySanitizer cannot track, so they build it plainly.
	if os.getenv('SANITIZER_GITHUB_JOB') == 'sanitize-memory-clang'
		&& os.getenv('PKG_CONFIG_PATH').contains('v-msan-sqlite') {
		args << ['-cc', 'clang', '-gc', 'none', '-cflags', '-fsanitize=memory']
	}
	build := os.exec([@VEXE, ...args, '-o', binary, input])
	assert build.exit_code == 0, build.output
	result := os.exec([binary])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'ok', result.output
}
