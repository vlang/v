import os
import v.tempname

const orm_schema_model_source = "import db.sqlite
struct User {
	id   int    @[primary; sql: serial]
	name string
	age  int
}
fn main() {
	db := sqlite.connect(':memory:')!
	sql db {
		select from User where name == 'x'
	} or {}
}
"

fn schema_text(table string, columns []string) string {
	mut lines := ['orm-schema\t1\tsqlite', 'table\t${table}']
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

fn test_orm_schema_check_accepts_matching_schema() ! {
	result := orm_schema_check(schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
		'age\tINTEGER\t0\t0\t0\t',
	]), orm_schema_model_source)!
	assert result.exit_code == 0, result.output
	assert !result.output.contains('ORM:')
}

fn test_orm_schema_check_reports_missing_table_and_column() ! {
	missing_table_job := spawn orm_schema_check(schema_text('other', [
		'id\tINTEGER\t0\t1\t0\t',
	]), orm_schema_model_source)
	missing_column := orm_schema_check(schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
	]), orm_schema_model_source)!
	missing_table := missing_table_job.wait()!
	assert missing_table.exit_code != 0
	assert missing_table.output.contains('table `user` does not exist in the database schema')
	assert missing_column.exit_code != 0
	assert missing_column.output.contains('column `user.age`')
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

fn test_orm_schema_check_uses_the_table_attribute() ! {
	source := "import db.sqlite
@[table: 'customers']
struct User {
	id   int    @[primary; sql: serial]
	name string
}
fn main() {
	db := sqlite.connect(':memory:')!
	sql db {
		select from User where name == 'x'
	} or {}
}
"
	result := orm_schema_check(schema_text('customers', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
	]), source)!
	assert result.exit_code == 0, result.output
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
	addr Addr   @[sql: 'home']
}
fn main() {
	db := sqlite.connect(':memory:')!
	sql db {
		create table Addr
		create table User
	}!
	users := sql db {
		select from User
	}!
	println(users.len)
}
"

fn orm_schema_sub_struct_schema(user_columns []string) string {
	addr := schema_text('addr', ['id\tINTEGER\t0\t1\t0\t', 'city\tTEXT\t0\t0\t0\t'])
	user := schema_text('user', user_columns).all_after('orm-schema\t1\tsqlite\n')
	return addr + user
}

fn test_orm_schema_check_uses_the_field_name_for_sub_struct_columns() ! {
	// The columns `v orm dump` reports for a database created by the ORM: a
	// sub-struct field is stored in a column named after the field (or its
	// `@[sql: 'name']` override), not `<field>_id`.
	aliased_job := spawn orm_schema_check(orm_schema_sub_struct_schema([
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
		'home\tINTEGER\t0\t0\t0\t',
	]), orm_schema_sub_struct_source)
	plain_source := orm_schema_sub_struct_source.replace("addr Addr   @[sql: 'home']",
		'addr Addr')
	plain_job := spawn orm_schema_check(orm_schema_sub_struct_schema([
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
		'addr\tINTEGER\t0\t0\t0\t',
	]), plain_source)
	missing := orm_schema_check(orm_schema_sub_struct_schema([
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
	]), plain_source)!
	aliased := aliased_job.wait()!
	plain := plain_job.wait()!
	assert aliased.exit_code == 0, aliased.output
	assert !aliased.output.contains('ORM:')
	assert plain.exit_code == 0, plain.output
	assert !plain.output.contains('ORM:')
	assert missing.exit_code != 0
	assert missing.output.contains('column `user.addr` (field `addr`)')
}
