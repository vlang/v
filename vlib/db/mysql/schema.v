module mysql

import orm.schema as orm_schema

// schema_snapshot reads the tables, columns, unique constraints and foreign
// keys of the connected database into a dialect-independent snapshot.
pub fn (mut db DB) schema_snapshot() !orm_schema.Schema {
	mut snapshot := orm_schema.Schema{
		dialect: .mysql
	}
	for row in db.exec("SELECT table_name, column_name, column_type, is_nullable,
		coalesce(column_default, ''), column_key
		FROM information_schema.columns
		WHERE table_schema = DATABASE()
		ORDER BY table_name, ordinal_position")! {
		table_name := row.vals[0]
		mut table := snapshot.tables[table_name] or {
			orm_schema.Table{
				name: table_name
			}
		}
		key := row.vals[5]
		table.columns << orm_schema.Column{
			name:       row.vals[1]
			sql_type:   row.vals[2]
			nullable:   row.vals[3] == 'YES'
			default:    row.vals[4]
			is_primary: key == 'PRI'
			// A UNI key is a single-column unique constraint; MUL is not.
			is_unique:  key in ['PRI', 'UNI']
		}
		snapshot.tables[table_name] = table
	}
	for row in db.exec('SELECT table_name, column_name, referenced_table_name,
		referenced_column_name
		FROM information_schema.key_column_usage
		WHERE table_schema = DATABASE() AND referenced_table_name IS NOT NULL')! {
		table_name := row.vals[0]
		if table_name !in snapshot.tables {
			continue
		}
		snapshot.tables[table_name].foreign_keys << orm_schema.ForeignKey{
			column:     row.vals[1]
			table:      row.vals[2]
			ref_column: row.vals[3]
		}
	}
	return snapshot
}
