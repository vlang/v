module main

import db.sqlite

fn test_output_preserves_empty_text_and_sql_null() ! {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	rows := db.exec("select '' as a, null as b")!
	assert format(rows, .json, false) == '[{"a":"","b":null}]'
	assert format(rows, .csv, false) == ',NULL'
	assert format(rows, .line, false) == 'a: \nb: NULL'
	assert format(rows, .html, false).contains('<td></td><td>NULL</td>')
	assert format(rows, .quote, false) == "'',NULL"
	for mode in [OutputMode.table, .box, .markdown, .csv, .line, .html] {
		output := format_opts(rows, mode: mode, headers: false, nullvalue: 'missing')
		assert output.count('missing') == 1, output
	}
	db.exec('create table tbl (a, b)')!
	db.exec(format(rows, .insert, false))!
	assert db.exec_one("select a = '', b is null from tbl")!.vals == ['1', '1']
}
