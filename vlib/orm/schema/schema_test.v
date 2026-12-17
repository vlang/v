import orm.schema

fn sample_schema() schema.Schema {
	mut s := schema.Schema{
		dialect: .sqlite
	}
	s.tables['User'] = schema.Table{
		name:         'User'
		columns:      [
			schema.Column{
				name:       'id'
				sql_type:   'INTEGER'
				is_primary: true
			},
			schema.Column{
				name:     'name'
				sql_type: 'TEXT'
			},
			schema.Column{
				name:     'role_id'
				sql_type: 'INTEGER'
				nullable: true
				default:  'NULL'
			},
		]
		foreign_keys: [
			schema.ForeignKey{
				column:     'role_id'
				table:      'Role'
				ref_column: 'id'
			},
		]
	}
	s.tables['Role'] = schema.Table{
		name:    'Role'
		columns: [
			schema.Column{
				name:       'id'
				sql_type:   'INTEGER'
				is_primary: true
			},
		]
	}
	return s
}

fn test_encode_decode_round_trip() {
	original := sample_schema()
	decoded := schema.decode(original.encode())!
	assert decoded.dialect == .sqlite
	assert decoded.table_names() == ['Role', 'User']
	user := decoded.table('User') or { panic('User is missing') }
	assert user.columns.len == 3
	assert user.columns[0].name == 'id'
	assert user.columns[0].is_primary
	assert !user.columns[1].nullable
	assert user.columns[2].nullable
	assert user.columns[2].default == 'NULL'
	assert user.foreign_keys.len == 1
	assert user.foreign_keys[0].table == 'Role'
	assert decoded.column('User', 'role_id') or { panic('role_id is missing') }.nullable
	assert decoded.column('User', 'missing') == none
	assert decoded.table('Missing') == none
}

fn test_encode_is_deterministic_and_sorted() {
	mut first := schema.Schema{}
	first.tables['b'] = schema.Table{
		name:    'b'
		columns: [schema.Column{
			name:     'x'
			sql_type: 'TEXT'
		}]
	}
	first.tables['a'] = schema.Table{
		name: 'a'
	}
	mut second := schema.Schema{}
	second.tables['a'] = schema.Table{
		name: 'a'
	}
	second.tables['b'] = schema.Table{
		name:    'b'
		columns: [schema.Column{
			name:     'x'
			sql_type: 'TEXT'
		}]
	}
	assert first.encode() == second.encode()
	assert first.encode().split_into_lines()[1] == 'table\ta'
}

fn test_fields_with_separators_round_trip() {
	mut s := schema.Schema{
		dialect: .pg
	}
	s.tables['odd name'] = schema.Table{
		name:    'odd name'
		columns: [
			schema.Column{
				name:     'weird\tcolumn'
				sql_type: 'character varying(20)'
				default:  'a\\b\nc\rd'
			},
		]
	}
	decoded := schema.decode(s.encode())!
	assert decoded.dialect == .pg
	column := decoded.column('odd name', 'weird\tcolumn') or { panic('weird column is missing') }
	assert column.sql_type == 'character varying(20)'
	assert column.default == 'a\\b\nc\rd'
}

fn test_classify() {
	assert schema.classify(.sqlite, 'INTEGER') == .integer
	assert schema.classify(.sqlite, 'TEXT') == .text
	assert schema.classify(.sqlite, 'REAL') == .float
	assert schema.classify(.sqlite, 'BOOLEAN') == .boolean
	assert schema.classify(.sqlite, 'DATETIME') == .time
	assert schema.classify(.sqlite, 'JSON') == .json
	assert schema.classify(.sqlite, '') == .unknown
	assert schema.classify(.pg, 'integer') == .integer
	assert schema.classify(.pg, 'bigint') == .integer
	assert schema.classify(.pg, 'character varying(255)') == .text
	assert schema.classify(.pg, 'double precision') == .float
	assert schema.classify(.pg, 'numeric(10,2)') == .decimal
	assert schema.classify(.pg, 'boolean') == .boolean
	assert schema.classify(.pg, 'timestamp without time zone') == .time
	assert schema.classify(.pg, 'timestamp with time zone') == .time
	assert schema.classify(.pg, 'uuid') == .uuid
	assert schema.classify(.pg, 'jsonb') == .json
	assert schema.classify(.pg, 'bytea') == .blob
	assert schema.classify(.mysql, 'int(11)') == .integer
	assert schema.classify(.mysql, 'tinyint(1)') == .boolean
	assert schema.classify(.mysql, 'varchar(255)') == .text
	assert schema.classify(.mysql, 'datetime') == .time
	assert schema.classify(.mysql, 'double') == .float
	assert schema.classify(.mysql, 'decimal(10,2)') == .decimal
	assert schema.classify(.mysql, 'blob') == .blob
	assert schema.classify(.unknown, 'some custom type') == .unknown
}

fn decode_fails(input string) bool {
	if _ := schema.decode(input) {
		return false
	}
	return true
}

fn test_decode_rejects_bad_input() {
	assert decode_fails('')
	assert decode_fails('not-a-header')
	assert decode_fails('orm-schema\t99\tsqlite\n')
	assert decode_fails('orm-schema\t1\tsqlite\ntable\tA\ntable\tA\n')
	assert decode_fails('orm-schema\t1\tsqlite\nbogus\tA\n')
	assert decode_fails('orm-schema\t1\tsqlite\ncolumn\tA\tid\tINTEGER\t0\t0\t0\t\n')
	assert !decode_fails('orm-schema\t1\tsqlite\ntable\tA\n')
}
