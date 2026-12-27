// vtest build: started_postgres?
module main

import bytes
import db.pg

fn test_copy_expert_reports_final_server_errors_and_leaves_connection_ready() {
	$if !network ? {
		return
	}
	mut c := pg.connect_direct(pg.Config{ user: 'postgres', password: '12345678', dbname: 'postgres' })!
	defer {
		c.close() or {}
	}
	c.exec('CREATE TEMP TABLE copy_integers (n int)')!
	mut input := bytes.new_buffer_with_bytes('1\nnot an integer\n'.bytes())
	if _ := c.copy_expert('COPY copy_integers FROM STDIN', mut input) {
		assert false, 'COPY FROM should reject invalid integers'
	} else {
		if err is pg.PgError {
			assert err.sqlstate == '22P02'
		} else {
			assert false, 'expected the PostgreSQL error, got ${err}'
		}
	}
	assert c.q_int('SELECT count(*) FROM copy_integers')! == 0
	mut output := bytes.new_buffer()
	if _ := c.copy_expert('COPY (SELECT 10 / n FROM generate_series(1, 0, -1) AS t(n)) TO STDOUT', mut output) {
		assert false, 'COPY TO should report division by zero'
	} else {
		if err is pg.PgError {
			assert err.sqlstate == '22012'
		} else {
			assert false, 'expected the PostgreSQL error, got ${err}'
		}
	}
	assert c.q_int('SELECT 1')! == 1
}
