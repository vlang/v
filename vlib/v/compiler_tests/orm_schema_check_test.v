import os
import v.tempname

const orm_schema_user = 'import db.sqlite
struct User {
	id   int    @[primary; sql: serial]
	name string
	age  int
}
'

const orm_schema_model_source = orm_schema_user + "fn main() {
	db := sqlite.connect(':memory:')!
	sql db {
		select from User where name == 'x'
	} or {}
}
"

fn schema_text(table string, columns []string) string {
	return 'orm-schema\t1\tsqlite\n' + schema_table(table, columns)
}

fn schema_table(table string, columns []string) string {
	mut lines := ['table\t${table}']
	for column in columns {
		lines << 'column\t${table}\t${column}'
	}
	return lines.join('\n') + '\n'
}

fn orm_schema_check(schema string, source string) !os.Result {
	dir := os.join_path(os.vtmp_dir(), 'v_orm_schema_check_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	schema_path := os.join_path(dir, 'schema.txt')
	source_path := os.join_path(dir, 'main.v')
	os.write_file(schema_path, schema)!
	os.write_file(source_path, source)!
	return os.exec([@VEXE, '-check', '-orm-schema', schema_path, source_path])
}

fn test_orm_schema_check_accepts_matching_schema_and_uses_the_table_attribute() ! {
	// Only the explicit table name exists for Account.
	source := orm_schema_user + "@[table: 'customers']
struct Account {
	id    int    @[primary; sql: serial]
	email string
}
fn main() {
	db := sqlite.connect(':memory:')!
	sql db {
		select from User where name == 'x'
	} or {}
	sql db {
		select from Account where email == 'x'
	} or {}
}
"
	users := schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
		'age\tINTEGER\t0\t0\t0\t',
	])
	customers := schema_table('customers', [
		'id\tINTEGER\t0\t1\t0\t',
		'email\tTEXT\t0\t0\t0\t',
	])
	result := orm_schema_check(users + customers, source)!
	assert result.exit_code == 0, result.output
	assert !result.output.contains('ORM:'), result.output
}

fn test_orm_schema_check_reports_missing_table_and_column() ! {
	// Account has no table. User has a table but no age column.
	schema := schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
	])
	expected := {
		'Account': 'table `account` does not exist in the database schema'
		'User':    'column `user.age` (field `age`) does not exist in the database schema'
	}
	// Check separately when the compiler may stop after the first error.
	flags := os.getenv('VFLAGS')
	limited := flags.contains('-message-limit') || flags.contains('-Wfatal-errors')
	models := expected.keys()
	groups := if limited { models.map([it]) } else { [models] }
	for group in groups {
		queries := group.map("sql db { select from ${it} where name == 'x' } or {}")
		source := orm_schema_user + "struct Account {
	id   int    @[primary; sql: serial]
	name string
}
fn main() {
	db := sqlite.connect(':memory:')!
	${queries.join('\n\t')}
}
"
		result := orm_schema_check(schema, source)!
		assert result.exit_code != 0, result.output
		errors := result.output.split_into_lines().filter(it.contains('error:') || it.contains('"severity":"error"'))
		assert errors.len == group.len, result.output
		for model in group {
			assert errors.any(it.contains('ORM: ${expected[model]}')), result.output
		}
	}
}

fn test_orm_schema_check_warns_about_nullable_and_mistyped_columns() ! {
	result := orm_schema_check(schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t1\t0\t0\t',
		'age\tTEXT\t0\t0\t0\t',
	]), orm_schema_model_source)!
	assert result.exit_code == 0, result.output
	assert result.output.contains('`user.name` is nullable, but `name` is not an option')
	assert result.output.contains('column `age` has type `TEXT`')
}

fn test_orm_schema_check_rejects_an_invalid_schema_file() ! {
	result := orm_schema_check('not a schema\n', orm_schema_model_source)!
	assert result.exit_code != 0
	assert result.output.contains('invalid ORM schema file')
}

const orm_schema_sub_struct_source = "import db.sqlite
struct Addr {
	id   int    @[primary; sql: serial]
	city string
}
struct User {
	id   int    @[primary; sql: serial]
	name string
	addr Addr
}
struct Customer {
	id   int    @[primary; sql: serial]
	name string
	addr Addr   @[sql: 'home']
}
fn main() {
	db := sqlite.connect(':memory:')!
	sql db {
		create table Addr
		create table User
		create table Customer
	}!
	users := sql db {
		select from User
	}!
	customers := sql db {
		select from Customer
	}!
	println(users.len)
	println(customers.len)
}
"

fn test_orm_schema_check_uses_the_field_name_for_sub_struct_columns() ! {
	// `v orm dump` uses the field name or its SQL override for a sub-struct.
	// Separate tables ensure that one mapping cannot satisfy the other.
	addr := schema_text('addr', ['id\tINTEGER\t0\t1\t0\t', 'city\tTEXT\t0\t0\t0\t'])
	columns := ['id\tINTEGER\t0\t1\t0\t', 'name\tTEXT\t0\t0\t0\t']
	customer := schema_table('customer', [...columns, 'home\tINTEGER\t0\t0\t0\t'])
	user := schema_table('user', [...columns, 'addr\tINTEGER\t0\t0\t0\t'])
	matching_schema := addr + customer + user
	missing_schema := addr + customer + schema_table('user', columns)
	matching_job := spawn orm_schema_check(matching_schema, orm_schema_sub_struct_source)
	missing := orm_schema_check(missing_schema, orm_schema_sub_struct_source)!
	matching := matching_job.wait()!
	assert matching.exit_code == 0, matching.output
	assert !matching.output.contains('ORM:'), matching.output
	assert missing.exit_code != 0, missing.output
	assert missing.output.contains('column `user.addr` (field `addr`)'), missing.output
}
