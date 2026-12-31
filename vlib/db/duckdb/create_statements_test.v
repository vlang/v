// vtest build: present_duckdb?
module duckdb

import orm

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
	statements := create_statements(orm.Table{ name: 'notes' }, fields)!
	assert statements == [
		'CREATE SEQUENCE IF NOT EXISTS seq_notes;',
		"CREATE TABLE IF NOT EXISTS `notes` (`id` BIGINT DEFAULT nextval('seq_notes') NOT NULL, `a;b` TEXT DEFAULT 'x; y' NOT NULL, PRIMARY KEY(`id`));",
		'CREATE INDEX IF NOT EXISTS "idx_notes" ON "notes" ("a;b");',
	]
}
