module schema

fn test_dialect_str_and_parse() {
	assert Dialect.sqlite.str() == 'sqlite'
	assert Dialect.pg.str() == 'pg'
	assert Dialect.mysql.str() == 'mysql'
	assert Dialect.mssql.str() == 'mssql'
	assert Dialect.unknown.str() == 'unknown'
	assert dialect_from_str('sqlite') == .sqlite
	assert dialect_from_str('pg') == .pg
	assert dialect_from_str('mysql') == .mysql
	assert dialect_from_str('mssql') == .mssql
	assert dialect_from_str('oracle') == .unknown
}

fn test_classify_sqlite_affinities() {
	assert classify(.sqlite, 'BOOLEAN') == .boolean
	assert classify(.sqlite, 'JSON') == .json
	assert classify(.sqlite, 'DATE') == .time
	assert classify(.sqlite, 'TIME') == .time
	assert classify(.sqlite, 'BIGINT') == .integer
	assert classify(.sqlite, 'VARCHAR(20)') == .text
	assert classify(.sqlite, 'CLOB') == .text
	assert classify(.sqlite, 'BLOB') == .blob
	assert classify(.sqlite, 'FLOAT') == .float
	assert classify(.sqlite, 'DOUBLE') == .float
	assert classify(.sqlite, 'DECIMAL(10,2)') == .decimal
	assert classify(.sqlite, 'NUMERIC') == .decimal
	assert classify(.sqlite, 'MONEY') == .decimal
	assert classify(.sqlite, 'whatever') == .unknown
}

fn test_classify_pg_types() {
	assert classify(.pg, 'timestamp without time zone') == .time
	assert classify(.pg, 'timestamp with time zone') == .time
	assert classify(.pg, 'date') == .time
	assert classify(.pg, 'time') == .time
	assert classify(.pg, 'time without time zone') == .time
	assert classify(.pg, 'time(6)') == .time
	assert classify(.pg, 'interval') == .time
	assert classify(.pg, 'bool') == .boolean
	assert classify(.pg, 'json') == .json
	assert classify(.pg, 'jsonb') == .json
	assert classify(.pg, 'uuid') == .uuid
	assert classify(.pg, 'bytea') == .blob
	assert classify(.pg, 'numeric') == .decimal
	assert classify(.pg, 'decimal') == .decimal
	assert classify(.pg, 'money') == .decimal
	assert classify(.pg, 'numeric(8,2)') == .decimal
	assert classify(.pg, 'decimal(8,2)') == .decimal
	assert classify(.pg, 'real') == .float
	assert classify(.pg, 'double precision') == .float
	assert classify(.pg, 'float4') == .float
	assert classify(.pg, 'float8') == .float
	assert classify(.pg, 'smallint') == .integer
	assert classify(.pg, 'int2') == .integer
	assert classify(.pg, 'serial') == .integer
	assert classify(.pg, 'bigserial') == .integer
	assert classify(.pg, 'oid') == .integer
	assert classify(.pg, 'name') == .text
	assert classify(.pg, 'citext') == .text
	assert classify(.pg, 'character') == .text
	assert classify(.pg, 'varchar') == .text
	assert classify(.pg, 'char') == .text
	assert classify(.pg, 'bpchar') == .text
	assert classify(.pg, 'character varying(255)') == .text
	assert classify(.pg, 'varchar(10)') == .text
	assert classify(.pg, 'character(2)') == .text
	assert classify(.pg, 'char(2)') == .text
	assert classify(.pg, 'custom integer type') == .integer
	assert classify(.pg, 'something else') == .unknown
}

fn test_classify_mysql_types() {
	assert classify(.mysql, 'tinyint(1)') == .boolean
	assert classify(.mysql, 'int(11)') == .integer
	assert classify(.mysql, 'bigint') == .integer
	assert classify(.mysql, 'smallint') == .integer
	assert classify(.mysql, 'mediumint') == .integer
	assert classify(.mysql, 'tinyint') == .integer
	assert classify(.mysql, 'decimal(10,2)') == .decimal
	assert classify(.mysql, 'numeric') == .decimal
	assert classify(.mysql, 'money') == .decimal
	assert classify(.mysql, 'float') == .float
	assert classify(.mysql, 'double') == .float
	assert classify(.mysql, 'real') == .float
	assert classify(.mysql, 'json') == .json
	assert classify(.mysql, 'datetime') == .time
	assert classify(.mysql, 'timestamp') == .time
	assert classify(.mysql, 'date') == .time
	assert classify(.mysql, 'time') == .time
	assert classify(.mysql, 'year') == .time
	assert classify(.mysql, 'blob') == .blob
	assert classify(.mysql, 'binary(16)') == .blob
	assert classify(.mysql, 'varbinary(16)') == .blob
	assert classify(.mysql, 'varchar(10)') == .text
	assert classify(.mysql, 'text') == .text
	assert classify(.mysql, 'char(1)') == .text
	assert classify(.mysql, "enum('a','b')") == .text
	assert classify(.mysql, 'set(a,b)') == .text
	assert classify(.mysql, 'custom boolean') == .boolean
	assert classify(.mysql, 'weird') == .unknown
}

fn test_classify_generic_and_other_dialects() {
	assert classify(.mssql, 'BOOLEAN') == .boolean
	assert classify(.mssql, 'INTEGER') == .integer
	assert classify(.mssql, 'DATETIME') == .time
	assert classify(.mssql, 'JSON') == .json
	assert classify(.mssql, 'UUID') == .uuid
	assert classify(.mssql, 'NVARCHAR(10)') == .text
	assert classify(.mssql, 'CLOB') == .text
	assert classify(.mssql, 'BINARY') == .blob
	assert classify(.mssql, 'DOUBLE') == .float
	assert classify(.mssql, 'DECIMAL') == .decimal
	assert classify(.mssql, 'mytype') == .unknown
	assert classify(.unknown, 'INT') == .integer
	assert classify(.unknown, '') == .unknown
}

fn test_classify_rejects_array_and_range_types() {
	for dialect in [Dialect.pg, Dialect.mysql, Dialect.mssql, Dialect.unknown] {
		assert classify(dialect, 'integer[]') == .unknown
		assert classify(dialect, 'text[]') == .unknown
	}
	assert classify(.pg, 'int4range') == .unknown
	assert classify(.pg, 'daterange') == .unknown
	assert classify(.pg, 'numrange') == .unknown
	assert classify(.pg, '  DateMultiRange  ') == .unknown
	assert classify(.pg, 'nummultirange') == .unknown
	assert classify(.pg, 'point') == .unknown
	assert classify(.mysql, 'point') == .unknown
	assert classify(.pg, 'timestamp without time zone[]') == .unknown
	assert classify(.pg, 'custom integer type') == .integer
}

fn test_table_and_schema_lookups() {
	table := Table{
		name:    'A'
		columns: [
			Column{
				name:     'id'
				sql_type: 'INTEGER'
			},
		]
	}
	assert table.column('id') != none
	assert table.column('missing') == none
	mut s := Schema{}
	s.tables['A'] = table
	assert s.table('A') != none
	assert s.table('missing') == none
	assert s.column('A', 'id') != none
	assert s.column('A', 'missing') == none
	assert s.column('missing', 'id') == none
	assert s.table_names() == ['A']
}

fn test_encode_sorts_foreign_keys_and_uses_dialect() {
	mut s := Schema{
		dialect: .unknown
	}
	s.tables['A'] = Table{
		name:         'A'
		foreign_keys: [
			ForeignKey{
				column:     'z'
				table:      'B'
				ref_column: 'id'
			},
			ForeignKey{
				column:     'a'
				table:      'B'
				ref_column: 'id'
			},
		]
	}
	text := s.encode()
	assert text.starts_with('orm-schema\t1\tunknown\n')
	assert text.contains('table\tA\n')
	a_pos := text.index('fk\tA\ta') or { -1 }
	z_pos := text.index('fk\tA\tz') or { -1 }
	assert a_pos > 0
	assert z_pos > a_pos
}

fn test_escape_unescape_fields() {
	original := 'a\\b\tc\nd\re'
	escaped := escape_field(original)
	assert escaped == 'a\\\\b\\tc\\nd\\re'
	assert unescape_field(escaped)! == original
	assert unescape_field('plain')! == 'plain'
	unescape_field('trailing\\') or {
		assert err.msg().contains('trailing escape')
		return
	}
	assert false, 'a trailing escape must fail'
}

fn test_unescape_field_rejects_unknown_escape() {
	unescape_field('bad\\q') or {
		assert err.msg().contains('unknown escape')
		return
	}
	assert false, 'an unknown escape must fail'
}

fn test_decode_skips_blank_lines_and_parses_flags() {
	decoded := decode('orm-schema\t1\tsqlite\n\ntable\tA\n\ncolumn\tA\tid\tINTEGER\t1\t1\t0\t5\n')!
	assert decoded.dialect == .sqlite
	column := decoded.column('A', 'id') or { panic('id is missing') }
	assert column.nullable
	assert column.is_primary
	assert !column.is_unique
	assert column.default == '5'
}

fn test_decode_record_errors() {
	cases := [
		['', 'empty ORM schema'],
		['not-a-header', 'invalid ORM schema header'],
		['orm-schema\t99\tsqlite\n', 'unsupported ORM schema format version'],
		['orm-schema\t1\tsqlite\ntable\n', 'invalid table record'],
		['orm-schema\t1\tsqlite\ntable\tA\ntable\tA\n', 'duplicate table'],
		['orm-schema\t1\tsqlite\ncolumn\tA\tid\tINTEGER\t0\t0\t0\n', 'invalid column record'],
		['orm-schema\t1\tsqlite\ncolumn\tB\tid\tINTEGER\t0\t0\t0\t\n', 'column for unknown table'],
		['orm-schema\t1\tsqlite\nfk\tA\tc\tB\n', 'invalid foreign key record'],
		['orm-schema\t1\tsqlite\ntable\tA\nfk\tB\tc\tC\tid\n', 'foreign key for unknown table'],
		['orm-schema\t1\tsqlite\nbogus\tA\n', 'unknown record'],
	]
	for pair in cases {
		decode(pair[0]) or {
			assert err.msg().contains(pair[1]), '${pair[0]} => ${err.msg()}'
			continue
		}
		assert false, 'decode must fail for ${pair[0]}'
	}
}
