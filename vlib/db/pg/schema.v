module pg

import orm.schema as orm_schema

// schema_snapshot reads the tables, columns, unique constraints and foreign
// keys of the `public` schema into a dialect-independent snapshot.
pub fn (mut db DB) schema_snapshot() !orm_schema.Schema {
	mut snapshot := orm_schema.Schema{
		dialect: .pg
	}
	columns := db.exec("SELECT c.table_name, c.column_name, c.data_type, c.is_nullable, coalesce(c.column_default, ''), c.udt_name
		FROM information_schema.columns c
		JOIN information_schema.tables t
			ON t.table_schema = c.table_schema AND t.table_name = c.table_name
		WHERE c.table_schema = 'public' AND t.table_type = 'BASE TABLE'
		ORDER BY c.table_name, c.ordinal_position")!
	for row in columns {
		table_name := row.val(0)
		mut sql_type := row.val(2)
		// information_schema reports user defined types and arrays only by udt_name.
		if sql_type in ['USER-DEFINED', 'ARRAY'] {
			sql_type = row.val(5)
		}
		mut table := snapshot.tables[table_name] or {
			orm_schema.Table{
				name: table_name
			}
		}
		table.columns << orm_schema.Column{
			name:     row.val(1)
			sql_type: sql_type
			nullable: row.val(3) == 'YES'
			default:  row.val(4)
		}
		snapshot.tables[table_name] = table
	}
	for row in db.exec("SELECT tc.table_name, kcu.column_name, tc.constraint_type
		FROM information_schema.table_constraints tc
		JOIN information_schema.key_column_usage kcu
			ON tc.constraint_name = kcu.constraint_name AND tc.table_schema = kcu.table_schema
		WHERE tc.table_schema = 'public' AND tc.constraint_type IN ('PRIMARY KEY', 'UNIQUE')")! {
		table_name := row.val(0)
		column_name := row.val(1)
		if table_name !in snapshot.tables {
			continue
		}
		for i in 0 .. snapshot.tables[table_name].columns.len {
			if snapshot.tables[table_name].columns[i].name != column_name {
				continue
			}
			if row.val(2) == 'PRIMARY KEY' {
				snapshot.tables[table_name].columns[i].is_primary = true
			} else {
				snapshot.tables[table_name].columns[i].is_unique = true
			}
			break
		}
	}
	for row in db.exec("SELECT tc.table_name, kcu.column_name, ccu.table_name, ccu.column_name
		FROM information_schema.table_constraints tc
		JOIN information_schema.key_column_usage kcu
			ON tc.constraint_name = kcu.constraint_name AND tc.table_schema = kcu.table_schema
		JOIN information_schema.constraint_column_usage ccu
			ON ccu.constraint_name = tc.constraint_name AND ccu.table_schema = tc.table_schema
		WHERE tc.table_schema = 'public' AND tc.constraint_type = 'FOREIGN KEY'")! {
		table_name := row.val(0)
		if table_name !in snapshot.tables {
			continue
		}
		snapshot.tables[table_name].foreign_keys << orm_schema.ForeignKey{
			column:     row.val(1)
			table:      row.val(2)
			ref_column: row.val(3)
		}
	}
	return snapshot
}
