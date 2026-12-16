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

fn orm_schema_test_dir() !string {
	dir := os.join_path(os.vtmp_dir(), 'v3_orm_schema_check_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	return dir
}

fn orm_schema_check(dir string, schema string, source string) !os.Result {
	schema_path := os.join_path(dir, 'schema.txt')
	source_path := os.join_path(dir, 'main.v')
	os.write_file(schema_path, schema)!
	os.write_file(source_path, source)!
	return os.exec([@VEXE, '-check', '-orm-schema', schema_path, source_path])
}

fn test_orm_schema_check_accepts_matching_schema() ! {
	dir := orm_schema_test_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
	result := orm_schema_check(dir, schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
		'age\tINTEGER\t0\t0\t0\t',
	]), orm_schema_model_source)!
	assert result.exit_code == 0, result.output
	assert !result.output.contains('ORM:')
}

fn test_orm_schema_check_reports_missing_table_and_column() ! {
	dir := orm_schema_test_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
	result := orm_schema_check(dir, schema_text('other', [
		'id\tINTEGER\t0\t1\t0\t',
	]), orm_schema_model_source)!
	assert result.exit_code != 0
	assert result.output.contains('table `user` does not exist in the database schema')

	result2 := orm_schema_check(dir, schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
	]), orm_schema_model_source)!
	assert result2.exit_code != 0
	assert result2.output.contains('column `user.age`')
}

fn test_orm_schema_check_warns_about_nullable_and_mistyped_columns() ! {
	dir := orm_schema_test_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
	result := orm_schema_check(dir, schema_text('user', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t1\t0\t0\t',
		'age\tTEXT\t0\t0\t0\t',
	]), orm_schema_model_source)!
	assert result.exit_code == 0, result.output
	assert result.output.contains('`user.name` is nullable, but `name` is not an option')
	assert result.output.contains('column `age` has type `TEXT`')
}

fn test_orm_schema_check_uses_the_table_attribute() ! {
	dir := orm_schema_test_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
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
	result := orm_schema_check(dir, schema_text('customers', [
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
	]), source)!
	assert result.exit_code == 0, result.output
}

fn test_orm_schema_check_rejects_an_invalid_schema_file() ! {
	dir := orm_schema_test_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
	result := orm_schema_check(dir, 'not a schema\n', orm_schema_model_source)!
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
	dir := orm_schema_test_dir()!
	defer {
		os.rmdir_all(dir) or {}
	}
	// The columns `v orm dump` reports for a database created by the ORM: a
	// sub-struct field is stored in a column named after the field (or its
	// `@[sql: 'name']` override), not `<field>_id`.
	result := orm_schema_check(dir, orm_schema_sub_struct_schema([
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
		'home\tINTEGER\t0\t0\t0\t',
	]), orm_schema_sub_struct_source)!
	assert result.exit_code == 0, result.output
	assert !result.output.contains('ORM:')

	plain_source := orm_schema_sub_struct_source.replace("addr Addr   @[sql: 'home']",
		'addr Addr')
	result2 := orm_schema_check(dir, orm_schema_sub_struct_schema([
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
		'addr\tINTEGER\t0\t0\t0\t',
	]), plain_source)!
	assert result2.exit_code == 0, result2.output
	assert !result2.output.contains('ORM:')

	result3 := orm_schema_check(dir, orm_schema_sub_struct_schema([
		'id\tINTEGER\t0\t1\t0\t',
		'name\tTEXT\t0\t0\t0\t',
	]), plain_source)!
	assert result3.exit_code != 0
	assert result3.output.contains('column `user.addr` (field `addr`)')
}
