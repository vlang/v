// vtest build: db_pg?
module db

import db.pg

fn test_pg_driver_supports_prepared_statements() {
	// No live server is needed to check that the adapter satisfies the
	// interface; the zero connection is never used for I/O here.
	mut concrete := PgDriver{}
	mut driver := Driver(concrete)
	assert driver is PrepareDriver, 'the built-in pg driver must prepare statements'
}

fn test_pg_config_from_driver_config_leaves_host_port_unset() {
	config := pg_config_from_driver_config(DriverConfig{})!
	assert config.host == ''
	assert config.port == 0

	configured := pg_config_from_driver_config(DriverConfig{
		host: 'db.example.com'
		port: 15432
	})!
	assert configured.host == 'db.example.com'
	assert configured.port == 15432
}

fn test_pg_result_to_rows_copies_column_names() {
	mut vals := []?string{}
	vals << 'alice'
	vals << none
	result := pg.Result{
		cols:  {
			'name':    0
			'deleted': 1
		}
		names: ['name', 'deleted']
		rows:  [
			pg.Row{
				vals: vals
			},
		]
	}

	rows := pg_result_to_rows(result)
	assert rows.len == 1
	assert rows[0].names == ['name', 'deleted']
	assert rows[0].val(0) == 'alice'
	assert rows[0].get_string('name') == 'alice'
	assert rows[0].get_string('deleted') == ''
	row := nullable_from_options(rows[0], result.rows[0].vals)
	assert row.val_opt(1) == none
	assert !row.is_null(0)
}
