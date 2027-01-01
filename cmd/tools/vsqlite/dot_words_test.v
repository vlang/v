module main

import db.sqlite
import os

fn test_quoted_arguments_of_dot_commands() ! {
	folder := os.join_path(os.vtmp_dir(), 'vsqlite words ${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	mut app := App{ db: sqlite.connect(':memory:')! }
	defer { app.db.close() or {} }
	path := os.join_path(folder, "it's my data.db")
	assert app.dot_cmd('.open "${path}"')
	assert app.db_path == path
	assert os.is_file(path)
	app.db.exec('CREATE TABLE "my table"(id)')!
	file := os.join_path(folder, 'some rows.csv')
	os.write_file(file, 'id\n1\n')!
	assert app.dot_cmd('.import \'${file}\' "my table"')
	assert app.db.exec('SELECT id FROM "my table"')![0].vals == ['1']
	app.dot_cmd('.mode insert "my table"')
	assert app.insert_table == '"my table"'
	app.dot_cmd('.nullvalue ""')
	assert app.nullvalue == ''
	copy := os.join_path(folder, 'a copy.db')
	assert app.dot_cmd('.backup "${copy}"')
	assert os.is_file(copy)
}

fn test_split_dot_words() {
	assert split_dot_words('.open  a.db ') == ['.open', 'a.db']
	assert split_dot_words('.import "a b.csv" "t""1"') == ['.import', '"a b.csv"', '"t""1"']
	assert split_dot_words(".open it's.db") == ['.open', "it's.db"]
	assert split_dot_words('.open "a b') == ['.open', '"a', 'b']
	assert split_dot_words('.import f "main".t x') == ['.import', 'f', '"main".t', 'x']
	assert unquote_dot_word("'it''s'") == "it's"
	assert unquote_dot_word('"') == '"'
}

fn test_text_of_dot_commands_is_not_changed() {
	cmd := [@VEXE, '-no-prod-options', 'sqlite', ':memory:']
	printed := os.exec([...cmd, '.print a    "b"'])
	assert printed.output.trim_space() == 'a    "b"'
	shell := os.exec([...cmd, ".shell echo 'a    b'"])
	assert shell.output.contains('a    b'), shell.output
	explained := os.exec([...cmd, ".explain select * from 'a  b'"])
	assert explained.output.contains('no such table: a  b'), explained.output
}
