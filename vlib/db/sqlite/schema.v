module sqlite

import orm.schema as orm_schema

// schema_snapshot reads the tables, columns, unique constraints and foreign
// keys of the database into a dialect-independent snapshot.
pub fn (db &DB) schema_snapshot() !orm_schema.Schema {
	mut snapshot := orm_schema.Schema{
		dialect: .sqlite
	}
	for table_name in db.tables()! {
		mut table := orm_schema.Table{
			name: table_name
		}
		escaped := table_name.replace('"', '""')
		for row in db.exec_map('PRAGMA table_info("${escaped}")')! {
			is_primary := row['pk'].int() > 0
			table.columns << orm_schema.Column{
				name:       row['name']
				sql_type:   row['type']
				nullable:   row['notnull'] == '0' && !is_primary
				default:    row['dflt_value']
				is_primary: is_primary
			}
		}
		for index_row in db.exec_map('PRAGMA index_list("${escaped}")')! {
			if index_row['unique'] != '1' {
				continue
			}
			index_name := index_row['name'].replace('"', '""')
			index_columns := db.exec_map('PRAGMA index_info("${index_name}")')!
			if index_columns.len != 1 {
				// A composite unique index does not make each of its columns unique.
				continue
			}
			column_name := index_columns[0]['name']
			for i in 0 .. table.columns.len {
				if table.columns[i].name == column_name {
					table.columns[i].is_unique = true
					break
				}
			}
		}
		for row in db.exec_map('PRAGMA foreign_key_list("${escaped}")')! {
			ref_table := row['table']
			ref_column := if row['to'] != '' {
				row['to']
			} else {
				primary_column_of(db, ref_table)
			}
			table.foreign_keys << orm_schema.ForeignKey{
				column:     row['from']
				table:      ref_table
				ref_column: ref_column
			}
		}
		snapshot.tables[table_name] = table
	}
	return snapshot
}

// primary_column_of returns the first primary key column of table, or ''.
fn primary_column_of(db &DB, table string) string {
	escaped := table.replace('"', '""')
	rows := db.exec_map('PRAGMA table_info("${escaped}")') or { return '' }
	for row in rows {
		if row['pk'].int() > 0 {
			return row['name']
		}
	}
	return ''
}
