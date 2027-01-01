module main

import db.sqlite
import os

fn split_dot_cmd_values(cmd string) ![]string {
	return split_dot_cmd_args(cmd)!.map(it.value)
}

fn test_split_dot_cmd_quotes_and_whitespace() ! {
	assert split_dot_cmd_values('')! == []string{}
	assert split_dot_cmd_values(' \t\r\n ')! == []string{}
	assert split_dot_cmd_values('.tables')! == ['.tables']
	assert split_dot_cmd_values('.mode insert tbl')! == ['.mode', 'insert', 'tbl']
	assert split_dot_cmd_values('.width 10 20')! == ['.width', '10', '20']
	assert split_dot_cmd_values('.open "my data.db"')! == ['.open', 'my data.db']
	assert split_dot_cmd_values(".open 'my data.db'")! == ['.open', 'my data.db']
	assert split_dot_cmd_values('.import\t  "my file.csv"   \'my table\'  ')! == [
		'.import',
		'my file.csv',
		'my table',
	]
	assert split_dot_cmd_values('.open "my dir"/data.db')! == ['.open', 'my dir/data.db']
	assert split_dot_cmd_values('.open "a b"c')! == ['.open', 'a bc']
	assert split_dot_cmd_values(".open O'Brien.db")! == ['.open', "O'Brien.db"]
	assert split_dot_cmd_values(".nullvalue don't")! == ['.nullvalue', "don't"]
	assert split_dot_cmd_values('.open pre"a b"post')! == ['.open', 'pre"a', 'b"post']
	assert split_dot_cmd_values('.open "a""b"')! == ['.open', 'a"b"']
	assert split_dot_cmd_values('.open "it\'s fine.db"')! == ['.open', "it's fine.db"]
	assert split_dot_cmd_values('.open \'say "hi".db\'')! == ['.open', 'say "hi".db']
	assert split_dot_cmd_values('.nullvalue ""')! == ['.nullvalue', '']
	assert split_dot_cmd_values(".nullvalue ''")! == ['.nullvalue', '']
	assert split_dot_cmd_values('.open "" ""')! == ['.open', '', '']
	assert split_dot_cmd_values('.prompt "sql> " "  ...> "')! == ['.prompt', 'sql> ', '  ...> ']
	assert split_dot_cmd_values('.open "données été/bázis.db"')! == ['.open',
		'données été/bázis.db']
	// Backslash handling in unquoted, single-quoted, and double-quoted args.
	assert split_dot_cmd_values('.open C:\\Users\\data.db')! == ['.open', 'C:\\Users\\data.db']
	assert split_dot_cmd_values(".open 'C:\\Users\\new\\my data.db'")! == [
		'.open',
		'C:\\Users\\new\\my data.db',
	]
	assert split_dot_cmd_values(".open 'C:\\my dir\\'")! == ['.open', 'C:\\my dir\\']
	assert split_dot_cmd_values('.open "C:\\Users\\new\\test\\my data.db"')! == [
		'.open',
		'C:\\Users\\new\\test\\my data.db',
	]
	assert split_dot_cmd_values('.open "a\\"b.db"')! == ['.open', 'a"b.db']
	assert split_dot_cmd_values('.open "C:\\\\my dir\\\\"')! == ['.open', 'C:\\my dir\\']
	// Raw token text preserves SQLite identifier quoting for .import and .mode insert.
	assert split_dot_cmd_args('.import "my file.csv" "a.b"')![2].raw == '"a.b"'
	assert split_dot_cmd_args('.import file.csv "a""b"')![2].raw == '"a""b"'
	assert split_dot_cmd_args('.import file.csv "main.x".y')![2].raw == '"main.x".y'
	assert split_dot_cmd_args('.mode insert "order"')![2].raw == '"order"'
	// Unclosed quotes at token start fail with an error rather than panicking or silently truncating.
	for bad in ['.open "my data.db', ".open 'my data.db", '.open "a\\', '.open "', ".open '"] {
		if _ := split_dot_cmd_values(bad) {
			assert false, 'expected error for: ${bad}'
		}
	}
}

fn test_dot_cmd_quoted_args_and_paths() ! {
	dir := os.join_path(os.vtmp_dir(), 'vsqlite quoted ${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }

	mut app := App{
		db:      sqlite.connect(':memory:')!
		db_path: ':memory:'
	}
	defer { app.db.close() or {} }

	db_path := os.join_path(dir, 'my data.db')
	assert app.dot_cmd('.open "${db_path}"')
	assert app.db_path == db_path
	assert os.is_file(db_path)

	single_db_path := os.join_path(dir, 'single data.db')
	assert app.dot_cmd(".open '${single_db_path}'")
	assert app.db_path == single_db_path
	assert os.is_file(single_db_path)

	script_path := os.join_path(dir, 'init script.sql')
	os.write_file(script_path,
		"CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT);\nINSERT INTO items VALUES (1, 'alpha');\n")!
	assert app.dot_cmd('.read "${script_path}"')

	out_path := os.join_path(dir, 'my output.txt')
	assert app.dot_cmd('.output "${out_path}"')
	assert app.run('SELECT name FROM items')
	assert app.dot_cmd('.output -')
	assert os.read_file(out_path)!.contains('alpha')

	export_path := os.join_path(dir, 'my export.csv')
	assert app.dot_cmd('.export "${export_path}"')
	assert os.read_file(export_path)!.contains('alpha')

	app.db.exec('CREATE TABLE "my imported" (name TEXT)')!
	assert app.dot_cmd('.import "${export_path}" "my imported"')
	assert app.db.exec_one('SELECT name FROM "my imported"')!.vals == ['alpha']

	app.db.exec('CREATE TABLE "a.b" (name TEXT)')!
	assert app.dot_cmd('.import "${export_path}" "a.b"')
	assert app.db.exec_one('SELECT name FROM "a.b"')!.vals == ['alpha']

	app.db.exec('CREATE TABLE "a""b" (name TEXT)')!
	assert app.dot_cmd('.import "${export_path}" "a""b"')
	assert app.db.exec_one('SELECT name FROM "a""b"')!.vals == ['alpha']

	app.db.exec('ATTACH ":memory:" AS "main.x"')!
	app.db.exec('CREATE TABLE "main.x".y (name TEXT)')!
	assert app.dot_cmd('.import "${export_path}" "main.x".y')
	assert app.db.exec_one('SELECT name FROM "main.x".y')!.vals == ['alpha']

	obrien_path := os.join_path(os.vtmp_dir(), "vsqlite_O'Brien_${os.getpid()}.db")
	defer { os.rm(obrien_path) or {} }
	mut obrien_app := App{
		db:      sqlite.connect(':memory:')!
		db_path: ':memory:'
	}
	defer { obrien_app.db.close() or {} }
	assert obrien_app.dot_cmd('.open ${obrien_path}')
	assert obrien_app.db_path == obrien_path
	assert os.is_file(obrien_path)

	assert app.dot_cmd('.mode insert "order"')
	assert app.insert_table == '"order"'
	assert app.dot_cmd('.mode table')

	dump_path := os.join_path(dir, 'my dump.sql')
	assert app.dot_cmd('.dump "${dump_path}"')
	assert os.read_file(dump_path)!.contains('my imported')

	backup_path := os.join_path(dir, 'my backup.db')
	assert app.dot_cmd('.backup "${backup_path}"')
	assert os.is_file(backup_path)
	mut backup_db := sqlite.connect(backup_path)!
	defer { backup_db.close() or {} }
	assert backup_db.exec_one('SELECT name FROM "my imported"')!.vals == ['alpha']

	assert app.dot_cmd('.nullvalue ""')
	assert app.nullvalue == ''
	assert app.dot_cmd('.nullvalue "no value"')
	assert app.nullvalue == 'no value'
	assert app.dot_cmd('.separator " | "')
	assert app.separator == ' | '
	assert app.dot_cmd('.separator "\\t"')
	assert app.separator == '\t'
	assert app.dot_cmd('.prompt "sql> " "  ...> "')
	assert app.prompt == 'sql> '
	assert app.prompt2 == '  ...> '

	// Unclosed quotes and whitespace-only input return false without changing state.
	assert !app.dot_cmd('.open "${dir}/unclosed.db')
	assert app.db_path == single_db_path
	assert !app.dot_cmd('\t')

	// Raw-text commands keep their quotes and apostrophes intact, including with tabs.
	assert app.dot_cmd(".explain SELECT 'a b' AS x")
	assert app.dot_cmd(".explain\tSELECT 'a b' AS x")
	assert app.dot_cmd(".print it's ok")
	flush_stdout()
	mut print_capture := os.stdio_capture()!
	print_ok := app.dot_cmd('.print\t"hi"')
	flush_stdout()
	print_lines, _ := print_capture.finish()
	assert print_ok
	assert print_lines.join('\n').contains('"hi"'), print_lines.str()
	$if !windows {
		for shell_cmd in ['.shell echo "a;b"', '.shell\techo "a;b"', '\t.shell echo "a;b"'] {
			flush_stdout()
			mut capture := os.stdio_capture()!
			ok := app.dot_cmd(shell_cmd)
			flush_stdout()
			lines, _ := capture.finish()
			assert ok, shell_cmd
			assert lines.join('\n').contains('a;b'), lines.str()
		}
	}
}
