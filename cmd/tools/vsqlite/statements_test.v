module main

fn test_sqlite_statement_boundaries() {
	trigger := "create trigger t after insert on a begin\ninsert into b values(case when new.i = 1 then ';' else 'b' end);"
	assert !stmt_complete([trigger])
	assert stmt_complete([trigger, 'end; -- done'])
	assert split_statements(trigger + '\nend; select 2;') == [trigger + '\nend', 'select 2']
	assert split_statements("-- don't split;\nselect ';'; /* ; */ select 3;") == [
		"-- don't split;\nselect ';'",
		'/* ; */ select 3',
	]
	assert split_statements('begin; commit;') == ['begin', 'commit']
	assert !stmt_complete(['select 1 -- ;'])
}

fn test_split_skips_trailing_comments() {
	assert split_statements('select 1; -- done') == ['select 1']
	assert split_statements('select 1; /* done */ -- finished') == ['select 1']
	assert split_statements('/* ; */; select 1; /* ; */') == ['select 1']
}
