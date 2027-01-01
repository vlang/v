import db.sqlite

fn check_independent_rows(mut rows []sqlite.Row) {
	assert rows.len == 2
	assert rows[0].names == ['label']
	assert rows[1].names == ['label']
	assert rows[0].vals == ['one']
	assert rows[1].vals == ['two']
	rows[0].names[0] = 'changed'
	assert rows[1].names == ['label']
}

fn test_row_names_are_independent() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or { panic(err) }
	}
	mut rows := db.exec("select 'one' as label union all select 'two'")!
	check_independent_rows(mut rows)
	mut parameter_rows := db.exec_param_many('select ? as label_value', ['one'])!
	assert parameter_rows.len == 1
	parameter_rows = db.exec_param_many('select ? as label union all select ?', ['one', 'two'])!
	check_independent_rows(mut parameter_rows)
	mut batch_rows := db.exec_param_many('select ? as label union all select ?', [[
		'one',
		'two',
	]])!
	check_independent_rows(mut batch_rows)
	stmt := db.prepare_stmt('select ? as label union all select ?')!
	defer {
		stmt.close()
	}
	mut prepared_rows := stmt.exec_param_many(['one', 'two'])!
	check_independent_rows(mut prepared_rows)
}

fn test_bound_text_survives_until_step() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or { panic(err) }
	}
	db.exec('create table users (name text, city text)')!
	db.exec_param2('insert into users values (?, ?)', 'Ann', 'Rotterdam')!
	row := db.exec_one('select name, city from users')!
	assert row.vals == ['Ann', 'Rotterdam']
}
