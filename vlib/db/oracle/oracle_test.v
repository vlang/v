// vtest build: present_oracle?
module oracle

import orm

fn test_config_dsn_string() {
	cfg := Config{
		host:    'db.example.com'
		port:    1522
		service: 'ORCLPDB1'
	}
	assert cfg.dsn_string() == '//db.example.com:1522/ORCLPDB1'

	default_port := Config{
		host: 'db.example.com'
		sid:  'ORCL'
	}
	assert default_port.dsn_string() == '//db.example.com:1521/ORCL'

	alias := Config{
		dsn: 'MY_TNS_ALIAS'
	}
	assert alias.dsn_string() == 'MY_TNS_ALIAS'

	empty := Config{}
	assert empty.dsn_string() == ''
}

fn test_select_limit_rewrite() {
	cfg := orm.SelectConfig{
		table:      orm.Table{ name: 'users' }
		fields:     ['id']
		types:      [typeof[int]().idx]
		has_limit:  true
		has_offset: true
	}
	q := oracle_select_query(cfg, orm.QueryData{})
	assert q.contains('OFFSET :2 ROWS FETCH FIRST :1 ROWS ONLY'), q

	no_offset := orm.SelectConfig{
		table:     orm.Table{ name: 'users' }
		fields:    ['id']
		types:     [typeof[int]().idx]
		has_limit: true
	}
	q2 := oracle_select_query(no_offset, orm.QueryData{})
	assert q2.contains('FETCH FIRST :1 ROWS ONLY'), q2
	assert !q2.contains('LIMIT'), q2
}

fn test_savepoint_name_validation() {
	assert valid_savepoint('sp_1')
	assert !valid_savepoint('')
	assert !valid_savepoint('bad name')
	assert !valid_savepoint('DROP TABLE users')
}

fn test_closed_connection_reports_error() {
	mut conn := Connection{}
	_ = conn.exec('SELECT 1 FROM DUAL', []) or {
		assert err.msg().contains('not open')
		return
	}
	assert false, 'closed connection should fail'
}

fn test_orm_interface_conformance() {
	mut conn := Connection{}
	// These casts are compile-time conformance checks: Connection must satisfy
	// both ORM connection interfaces without any vlib/orm edits.
	_ = orm.Connection(conn)
	_ = orm.TransactionalConnection(conn)
}

fn test_limit_offset_bind_order() {
	// The recorder stands in for the OCI boundary: it captures the SQL and the
	// values that would be handed to OCIBindByPos, without a live client.
	mut conn := Connection{}
	conn.record_calls = true
	cfg := orm.SelectConfig{
		table:      orm.Table{ name: 'users' }
		fields:     ['id']
		types:      [typeof[int]().idx]
		has_limit:  true
		has_offset: true
	}
	// data.data carries [limit, offset] (10 and 20 respectively).
	data := orm.QueryData{
		data: [orm.Primitive(10), orm.Primitive(20)]
	}
	conn.select(cfg, data, orm.QueryData{})!
	assert conn.calls.len == 1
	assert conn.calls[0].query.contains('OFFSET :2 ROWS FETCH FIRST :1 ROWS ONLY')
	values := conn.calls[0].params.map(it.value)
	assert values == ['20', '10'], 'expected offset before limit, got ${values}'
}

fn test_sequence_ownership_per_table() {
	mut conn := Connection{}
	conn.record_calls = true
	serial_id := orm.TableField{ name: 'id', typ: orm.serial }
	conn.create(orm.new_table('alpha', []), [serial_id])!
	conn.create(orm.new_table('beta', []), [serial_id])!
	assert conn.sequences['alpha'] == 'alpha_id_SEQ'
	assert conn.sequences['beta'] == 'beta_id_SEQ'

	// Insert into alpha, then last_id() must read alpha's sequence even though
	// beta was the table created most recently.
	conn.calls.clear()
	conn.insert(orm.new_table('alpha', []), orm.QueryData{})!
	assert conn.last_insert_table == 'alpha'
	_ = conn.last_id()
	assert conn.calls.len == 2
	assert conn.calls[1].query == 'SELECT "alpha_id_SEQ".CURRVAL FROM DUAL', conn.calls[1].query

	// Dropping alpha must drop only alpha's sequence; beta's stays recorded.
	conn.calls.clear()
	conn.drop(orm.new_table('alpha', []))!
	assert conn.calls.any(it.query == 'DROP SEQUENCE "alpha_id_SEQ"')
	assert !conn.calls.any(it.query.contains('beta_id_SEQ'))
	assert 'alpha' !in conn.sequences
	assert conn.sequences['beta'] == 'beta_id_SEQ'
}

fn test_generated_sql_omits_client_terminator() {
	mut conn := Connection{}
	conn.record_calls = true
	conn.create(orm.new_table('test_table', []), [
		orm.TableField{ name: 'n', typ: typeof[int]().idx },
	])!
	assert conn.calls.len == 1
	assert !conn.calls[0].query.ends_with(';'), conn.calls[0].query
	assert !conn.calls[0].query.contains(';'), conn.calls[0].query

	cfg := orm.SelectConfig{
		table:  orm.Table{ name: 'test_table' }
		fields: ['n']
		types:  [typeof[int]().idx]
	}
	q := oracle_select_query(cfg, orm.QueryData{})
	assert !q.ends_with(';'), q
	assert q == 'SELECT "n" FROM "test_table"', q

	limit_cfg := orm.SelectConfig{
		table:      orm.Table{ name: 'users' }
		fields:     ['id']
		types:      [typeof[int]().idx]
		has_limit:  true
		has_offset: true
	}
	lq := oracle_select_query(limit_cfg, orm.QueryData{})
	assert !lq.ends_with(';'), lq
	assert !lq.contains(';'), lq
}

fn test_append_params_preserves_u64_max() {
	mut params := []Param{}
	append_params(mut params, orm.Primitive(u64(18446744073709551615)))
	assert params.len == 1
	assert params[0].value == '18446744073709551615', params[0].value

	params.clear()
	append_params(mut params, orm.Primitive(u64(42)))
	assert params[0].value == '42', params[0].value

	params.clear()
	append_params(mut params, orm.Primitive(u32(4294967295)))
	assert params[0].value == '4294967295', params[0].value
}

fn test_long_column_buffers_and_fetch_errors() {
	assert column_buffer_size(0, sqlt_clob) > 8000
	assert column_buffer_size(0, sqlt_lng) > 8000
	assert column_buffer_size(10, 1) == 4096
	assert column_buffer_size(40000, sqlt_lng) == 40001
	for col in [Column{ rcode: 1406 }, Column{ ind: 8000 }, Column{ ind: -2 },
		Column{ rlen: 2, buf: [u8(1)] }] {
		col.check_fetch(2) or {
			assert err.msg().contains('truncated value in column 2')
			continue
		}
		assert false
	}
	Column{ ind: -1 }.check_fetch(1)!
	Column{ buf: [u8(1), 0], rlen: 2 }.check_fetch(1)!
}

fn test_create_statements_keep_quoted_semicolons() {
	fields := [
		orm.TableField{
			name:  'id'
			typ:   orm.serial
			attrs: [VAttribute{ name: 'primary' }]
		},
		orm.TableField{
			name:  'note'
			typ:   typeof[string]().idx
			attrs: [
				VAttribute{ name: 'sql', has_arg: true, arg: 'a;b', kind: .string },
				VAttribute{ name: 'default', has_arg: true, arg: '`x; y`', kind: .string },
				VAttribute{ name: 'index' },
			]
		},
	]
	statements := create_statements(orm.Table{ name: 'notes' }, fields, 'notes_id_SEQ')!
	// OCI takes a single statement without the `;` terminator.
	assert statements == [
		'CREATE TABLE "notes" ("id" NUMBER DEFAULT "notes_id_SEQ".NEXTVAL NOT NULL, "a;b" VARCHAR2(4000) NOT NULL, PRIMARY KEY("id"))',
	]
}

fn test_serial_default_uses_sql_column_name() {
	fields := [
		orm.TableField{
			name:  'id'
			typ:   typeof[int]().idx
			attrs: [
				VAttribute{ name: 'primary' },
				VAttribute{ name: 'serial' },
				VAttribute{ name: 'sql', has_arg: true, arg: 'user_id', kind: .string },
			]
		},
	]
	statements := create_statements(orm.Table{ name: 'users' }, fields, 'users_id_SEQ')!
	assert statements == [
		'CREATE TABLE "users" ("user_id" NUMBER DEFAULT "users_id_SEQ".NEXTVAL NOT NULL, PRIMARY KEY("user_id"))',
	]
}

fn test_nested_savepoint_release_does_not_send_sql() ! {
	mut conn := Connection{ record_calls: true }
	conn.orm_savepoint('nested')!
	conn.orm_release_savepoint('nested')!
	conn.orm_savepoint('nested')!
	conn.orm_rollback_to('nested')!
	conn.orm_release_savepoint('nested')!
	assert conn.calls.map(it.query) == ['SAVEPOINT nested', 'SAVEPOINT nested',
		'ROLLBACK TO SAVEPOINT nested']
	conn.release_savepoint('bad name') or {
		assert err.msg().contains('invalid savepoint')
		return
	}
	assert false
}

fn test_offset_without_limit_uses_rows() ! {
	mut conn := Connection{ record_calls: true }
	config := orm.SelectConfig{
		table:      orm.Table{ name: 'users' }
		fields:     ['id']
		types:      [typeof[int]().idx]
		has_offset: true
	}
	conn.select(config, orm.QueryData{ data: [orm.Primitive(20)] }, orm.QueryData{})!
	assert conn.calls.len == 1
	assert conn.calls[0].query.ends_with(' OFFSET :1 ROWS')
	assert conn.calls[0].params.map(it.value) == ['20']
}

fn test_unsigned_values_are_decoded_without_signed_narrowing() {
	assert primitive_from_text('4294967295', typeof[u32]().idx) == orm.Primitive(u32(4294967295))
	assert primitive_from_text('18446744073709551615', typeof[u64]().idx) == orm.Primitive(u64(18446744073709551615))
	assert primitive_from_text('-42', typeof[i64]().idx) == orm.Primitive(i64(-42))
}

fn test_fetch_checks_column_status_and_length() ! {
	Column{ ind: -1 }.check_fetch(1)!
	Column{ buf: [u8(65), 0], rlen: 1 }.check_fetch(1)!
	for col in [Column{ ind: -2 }, Column{ ind: 5000 }, Column{ rcode: 1406 },
		Column{ rlen: 2, buf: [u8(65)] }, Column{ rcode: 1722 }] {
		col.check_fetch(2) or {
			assert err.msg().contains('column 2')
			continue
		}
		assert false
	}
}

struct FreshSerialRecord {
	id    int @[primary; sql: serial]
	label string
}

struct FreshAliasedRecord {
	key   int @[primary; serial; sql: 'record_id']
	label string
}

fn test_insert_resolves_sequence_without_creating_table() ! {
	mut conn := Connection{ record_calls: true }
	first := FreshSerialRecord{ label: 'one' }
	sql conn {insert first into FreshSerialRecord}!
	assert conn.calls.any(it.query == 'SELECT "freshserialrecord_id_SEQ".CURRVAL FROM DUAL'), conn.calls.str()
	conn.calls.clear()
	second := FreshAliasedRecord{ label: 'two' }
	sql conn {insert second into FreshAliasedRecord}!
	assert conn.calls.any(it.query == 'SELECT "freshaliasedrecord_key_SEQ".CURRVAL FROM DUAL'), conn.calls.str()
	assert conn.sequences.len == 0
	conn.drop(orm.new_table('freshaliasedrecord', []))!
	assert !conn.calls.any(it.query.starts_with('DROP SEQUENCE'))
	assert conn.last_id() == 0
	conn.insert(orm.new_table('plain', []), orm.QueryData{})!
	conn.calls.clear()
	assert conn.last_id() == 0
	assert conn.calls.len == 0
}

fn test_explicit_serial_id_skips_currval() ! {
	for create_here in [false, true] {
		mut conn := Connection{ record_calls: true }
		if create_here {
			sql conn {
				create table FreshAliasedRecord
			}!
		}
		generated := FreshAliasedRecord{ label: 'first' }
		sql conn {
			insert generated into FreshAliasedRecord
		}!
		assert conn.calls.last().query == 'SELECT "freshaliasedrecord_key_SEQ".CURRVAL FROM DUAL'
		conn.calls.clear()
		explicit := FreshAliasedRecord{ key: 42, label: 'second' }
		sql conn {
			insert explicit into FreshAliasedRecord
		}!
		assert conn.calls[0].query.contains('"record_id"')
		assert conn.calls[0].params[0].value == '42'
		assert conn.last_id() == 0
		assert conn.calls.len == 1
		assert ('freshaliasedrecord' in conn.sequences) == create_here
	}
}

struct ExistingUser {
	user_key int @[primary; sql: serial]
	name     string
}

fn test_last_id_after_insert_without_create() {
	mut conn := Connection{ record_calls: true }
	user := ExistingUser{ name: 'V' }
	sql conn {
		insert user into ExistingUser
	}!
	assert !conn.calls[0].query.ends_with(';')
	_ = conn.last_id()
	assert conn.calls.last().query == 'SELECT "existinguser_user_key_SEQ".CURRVAL FROM DUAL'
}

fn test_generated_update_and_delete_omit_terminators() ! {
	mut conn := Connection{ record_calls: true }
	table := orm.new_table('items', [])
	filter := orm.QueryData{ fields: ['id'], data: [orm.Primitive(1)], kinds: [.eq] }
	values := orm.QueryData{ fields: ['label'], data: [orm.Primitive('a;b')] }
	conn.update(table, values, filter)!
	conn.delete(table, filter)!
	assert conn.calls.len == 2
	assert conn.calls[0].params[0].value == 'a;b'
	for call in conn.calls {
		assert !call.query.ends_with(';')
	}
}
