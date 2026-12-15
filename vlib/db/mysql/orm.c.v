module mysql

import orm
import strconv
import time

// select is used internally by V's ORM for processing `SELECT ` queries.
pub fn (db DB) select(config orm.SelectConfig, data orm.QueryData, where orm.QueryData) ![][]orm.Primitive {
	where_with_tenant := orm.apply_tenant_filter(config.table, where)
	query := orm.orm_select_gen(config, '`', false, '?', 0, where_with_tenant)
	return db.select_query(config, query, where_with_tenant, data)
}

// select_plan executes a full SQL plan with subqueries and set operations.
pub fn (mut db DB) select_plan(config orm.SelectConfig, plan &orm.SqlQuery) ![][]orm.Primitive {
	filtered := orm.apply_tenant_filter_to_plan(config.table, plan)!
	query, bound := orm.orm_select_gen_plan(.mysql, '`', false, '?', 0, filtered)
	return db.select_query(config, query, bound, orm.QueryData{})
}

// select_query runs a rendered SELECT, binding the two QueryData groups and
// converting rows. Shared by select() and select_plan() so both paths use the
// same C-ABI result handling.
fn (db DB) select_query(config orm.SelectConfig, query string, where orm.QueryData, data orm.QueryData) ![][]orm.Primitive {
	mut result := [][]orm.Primitive{}
	mut stmt := db.init_stmt(query)
	stmt.prepare()!

	mysql_stmt_bind_query_data(mut stmt, where)!
	mysql_stmt_bind_query_data(mut stmt, data)!

	if data.data.len > 0 || where.data.len > 0 {
		stmt.bind_params()!
	}

	stmt.execute()!
	metadata := stmt.gen_metadata()
	fields := stmt.fetch_fields(metadata)
	num_fields := stmt.get_field_count()
	mut data_pointers := []&u8{cap: int(num_fields)}

	// Allocate memory for each column.
	for i in 0 .. num_fields {
		field := unsafe { fields[i] }
		match unsafe { FieldType(field.type) } {
			.type_tiny {
				data_pointers << unsafe { malloc(1) }
			}
			.type_short {
				data_pointers << unsafe { malloc(2) }
			}
			.type_long, .type_float {
				data_pointers << unsafe { malloc(4) }
			}
			.type_longlong, .type_double {
				data_pointers << unsafe { malloc(8) }
			}
			.type_time, .type_date, .type_datetime, .type_time2, .type_datetime2, .type_timestamp {
				data_pointers << unsafe { malloc(int(sizeof(C.MYSQL_TIME))) }
			}
			.type_decimal, .type_newdecimal, .type_string, .type_var_string, .type_blob,
			.type_tiny_blob, .type_medium_blob, .type_long_blob {
				// Memory will be allocated later dynamically depending on the length of the value.
				data_pointers << &u8(unsafe { nil })
			}
			else {
				return error("'${unsafe { FieldType(field.type) }}' is not yet implemented. Please create a new issue at https://github.com/vlang/v/issues/new")
			}
		}
	}

	mut lengths := []C.v_mysql_ulong{len: int(num_fields), init: 0}
	mut is_null := []C.v_mysql_bool{len: int(num_fields)}
	stmt.bind_res_abi(fields, data_pointers, lengths, is_null, num_fields)

	mut types := config.types.clone()
	mut field_types := []FieldType{}
	if config.aggregate_kind == .count {
		types = [orm.type_idx['u64']]
	}

	// Map stores column indexes and their binds in order to extract values
	// for these columns separately, with individual memory allocation for each value.
	mut string_binds_map := map[int]C.MYSQL_BIND{}

	for i, mut mysql_bind in stmt.res {
		field := unsafe { fields[i] }
		field_type := unsafe { FieldType(field.type) }
		field_types << field_type

		match field_type {
			.type_decimal, .type_newdecimal, .type_string, .type_var_string, .type_blob,
			.type_tiny_blob, .type_medium_blob, .type_long_blob {
				if field_type in [.type_decimal, .type_newdecimal] {
					mysql_bind.buffer_type = C.MYSQL_TYPE_STRING
				}
				string_binds_map[i] = mysql_bind
			}
			.type_long {
				mysql_bind.buffer_type = C.MYSQL_TYPE_LONG
			}
			.type_time, .type_date, .type_datetime, .type_timestamp {
				// FIXME: Allocate memory for blobs dynamically.
				mysql_bind.buffer_type = C.MYSQL_TYPE_BLOB
				mysql_bind.buffer_length = uint(FieldType.type_blob.get_len())
			}
			else {}
		}
	}

	stmt.bind_result_buffer()!
	stmt.store_result()!

	for {
		// Fetch every row from the `select` result.
		status := stmt.fetch_stmt()!
		is_error := status == 1
		are_no_rows_to_fetch := status == mysql_no_data

		if is_error || are_no_rows_to_fetch {
			break
		}

		// Fetch columns that should be allocated dynamically.
		for index, mut bind in string_binds_map {
			string_length := lengths[index] + 1
			data_pointers[index] = unsafe { malloc(string_length) }
			bind.buffer = data_pointers[index]
			bind.buffer_length = string_length
			bind.length = unsafe { nil }

			stmt.fetch_column(bind, index)!
		}

		mut row := data_pointers_to_primitives(is_null, data_pointers, types, field_types)!
		if config.aggregate_kind == .count && row.len > 0 {
			count_value := row[0]
			row[0] = match count_value {
				u64 { orm.Primitive(int(count_value)) }
				i64 { orm.Primitive(int(count_value)) }
				int { count_value }
				else { count_value }
			}
		}
		result << row
	}

	stmt.close()!

	return result
}

// insert is used internally by V's ORM for processing `INSERT ` queries
pub fn (db DB) insert(table orm.Table, data orm.QueryData) ! {
	mut converted_primitive_array := db.convert_query_data_to_primitives(table.name, data)!

	converted_primitive_data := orm.QueryData{
		fields:      data.fields
		data:        converted_primitive_array
		types:       data.types
		parentheses: data.parentheses
		kinds:       data.kinds
		auto_fields: data.auto_fields
		is_and:      data.is_and
		batch_rows:  data.batch_rows
		batch_key:   data.batch_key
	}

	query, converted_data := orm.orm_stmt_gen(.default, table, '`', .insert, false, '?', 1,
		converted_primitive_data, orm.QueryData{})
	mysql_stmt_worker(db, query, converted_data, orm.QueryData{})!
}

// update is used internally by V's ORM for processing `UPDATE ` queries
pub fn (db DB) update(table orm.Table, data orm.QueryData, where orm.QueryData) ! {
	where_with_tenant := orm.apply_tenant_filter(table, where)
	query, _ := orm.orm_stmt_gen(.default, table, '`', .update, false, '?', 1, data,
		where_with_tenant)
	mysql_stmt_worker(db, query, data, where_with_tenant)!
}

// delete is used internally by V's ORM for processing `DELETE ` queries
pub fn (db DB) delete(table orm.Table, where orm.QueryData) ! {
	where_with_tenant := orm.apply_tenant_filter(table, where)
	query, _ := orm.orm_stmt_gen(.default, table, '`', .delete, false, '?', 1, orm.QueryData{},
		where_with_tenant)
	mysql_stmt_worker(db, query, orm.QueryData{}, where_with_tenant)!
}

// last_id is used internally by V's ORM for post-processing `INSERT ` queries
pub fn (db DB) last_id() int {
	query := 'SELECT last_insert_id();'
	id := db.query(query) or { return 0 }

	return id.rows()[0].vals[0].int()
}

// create is used internally by V's ORM for processing table creation queries (DDL)
pub fn (db DB) create(table orm.Table, fields []orm.TableField) ! {
	query := orm.orm_table_gen(.mysql, table, '`', true, 0, fields, mysql_type_from_v, false) or {
		return err
	}
	mysql_stmt_worker(db, query, orm.QueryData{}, orm.QueryData{})!
}

// drop is used internally by V's ORM for processing table destroying queries (DDL)
pub fn (db DB) drop(table orm.Table) ! {
	query := 'DROP TABLE `${table.name}`;'
	mysql_stmt_worker(db, query, orm.QueryData{}, orm.QueryData{})!
}

// execute runs a raw SQL query and returns result rows as driver-agnostic orm.Row values,
// with column names populated from the result metadata.
pub fn (db DB) execute(query string) ![]orm.Row {
	mut guard := db.acquire_connection_guard()!
	defer {
		guard.release()
	}
	if C.mysql_query(guard.conn, query.str) != 0 {
		throw_mysql_error_for_conn(guard.conn)!
	}

	result := C.mysql_store_result(guard.conn)
	if result == unsafe { nil } {
		if get_errno(guard.conn) != 0 {
			throw_mysql_error_for_conn(guard.conn)!
		}
		return []orm.Row{}
	} else {
		res := Result{result}
		defer { unsafe { res.free() } }
		fields := res.fields()
		mut names := []string{}
		for f in fields {
			names << f.name
		}
		rows := res.rows()
		return rows.map(orm.Row{ vals: it.vals, names: names })
	}
}

// orm_begin starts a transaction for ORM helpers.
pub fn (mut db DB) orm_begin() ! {
	db.begin()!
}

// orm_commit commits a transaction for ORM helpers.
pub fn (mut db DB) orm_commit() ! {
	db.commit()!
}

// orm_rollback rolls back a transaction for ORM helpers.
pub fn (mut db DB) orm_rollback() ! {
	db.rollback()!
}

// orm_savepoint creates a savepoint for ORM helpers.
pub fn (mut db DB) orm_savepoint(name string) ! {
	db.savepoint(name)!
}

// orm_rollback_to rolls back to a savepoint for ORM helpers.
pub fn (mut db DB) orm_rollback_to(name string) ! {
	db.rollback_to(name)!
}

// orm_release_savepoint releases a savepoint for ORM helpers.
pub fn (mut db DB) orm_release_savepoint(name string) ! {
	db.release_savepoint(name)!
}

// mysql_stmt_worker executes the `query` with the provided `data` and `where` parameters
// without returning the result.
// This is commonly used for `INSERT`, `UPDATE`, `CREATE`, `DROP`, and `DELETE` queries.
fn mysql_stmt_worker(db DB, query string, data orm.QueryData, where orm.QueryData) ! {
	mut stmt := db.init_stmt(query)
	stmt.prepare()!

	mysql_stmt_bind_query_data(mut stmt, data)!
	mysql_stmt_bind_query_data(mut stmt, where)!

	if data.data.len > 0 || where.data.len > 0 {
		stmt.bind_params()!
	}

	stmt.execute()!
	stmt.close()!
}

// mysql_stmt_bind_query_data binds all the fields of `q` to the `stmt`.
fn mysql_stmt_bind_query_data(mut stmt Stmt, d orm.QueryData) ! {
	for data in d.data {
		stmt_bind_primitive(mut stmt, data)
	}
}

fn stmt_bind_array[T](mut stmt Stmt, data []T) {
	for element in data {
		stmt_bind_primitive(mut stmt, orm.Primitive(element))
	}
}

// stmt_bind_primitive binds the `data` to the `stmt`.
fn stmt_bind_primitive(mut stmt Stmt, data orm.Primitive) {
	match data {
		bool {
			stmt.bind_bool(&data)
		}
		i8 {
			stmt.bind_i8(&data)
		}
		i16 {
			stmt.bind_i16(&data)
		}
		int {
			stmt.bind_int(&data)
		}
		i64 {
			stmt.bind_i64(&data)
		}
		u8 {
			stmt.bind_u8(&data)
		}
		u16 {
			stmt.bind_u16(&data)
		}
		u32 {
			stmt.bind_u32(&data)
		}
		u64 {
			stmt.bind_u64(&data)
		}
		f32 {
			stmt.bind_f32(unsafe { &f32(&data) })
		}
		f64 {
			stmt.bind_f64(unsafe { &f64(&data) })
		}
		string {
			stmt.bind_text(data)
		}
		time.Time {
			unix := int(data.unix())
			stmt_bind_primitive(mut stmt, unix)
		}
		orm.InfixType {
			stmt_bind_primitive(mut stmt, data.right)
		}
		orm.Null {
			stmt.bind_null()
		}
		[]orm.Primitive {
			stmt_bind_array(mut stmt, data)
		}
		[]bool {
			stmt_bind_array(mut stmt, data)
		}
		[]f32 {
			stmt_bind_array(mut stmt, data)
		}
		[]f64 {
			stmt_bind_array(mut stmt, data)
		}
		[]i16 {
			stmt_bind_array(mut stmt, data)
		}
		[]i64 {
			stmt_bind_array(mut stmt, data)
		}
		[]i8 {
			stmt_bind_array(mut stmt, data)
		}
		[]int {
			stmt_bind_array(mut stmt, data)
		}
		[]string {
			stmt_bind_array(mut stmt, data)
		}
		[]time.Time {
			stmt_bind_array(mut stmt, data)
		}
		[]u16 {
			stmt_bind_array(mut stmt, data)
		}
		[]u32 {
			stmt_bind_array(mut stmt, data)
		}
		[]u64 {
			stmt_bind_array(mut stmt, data)
		}
		[]u8 {
			stmt_bind_array(mut stmt, data)
		}
		[]orm.InfixType {
			stmt_bind_array(mut stmt, data)
		}
	}
}

// data_pointers_to_primitives returns an array of `Primitive`
// cast from `data_pointers` using `types`.
fn data_pointers_to_primitives(is_null []C.v_mysql_bool, data_pointers []&u8, types []int, field_types []FieldType) ![]orm.Primitive {
	mut result := []orm.Primitive{}

	for i, data in data_pointers {
		mut primitive := orm.Primitive(0)
		if is_null[i] == 0 {
			if field_types[i] in [.type_decimal, .type_newdecimal] {
				decimal_value := unsafe { cstring_to_vstring(&char(data)) }
				primitive = decimal_string_to_primitive(decimal_value, types[i])!
				result << primitive
				continue
			}
			match types[i] {
				orm.type_idx['i8'] {
					primitive = *(unsafe { &i8(data) })
				}
				orm.type_idx['i16'] {
					primitive = *(unsafe { &i16(data) })
				}
				orm.type_idx['int'] {
					$if new_int ?&& x64 {
						primitive = match field_types[i] {
							.type_long { orm.Primitive(int(*(unsafe { &i32(data) }))) }
							.type_longlong { orm.Primitive(int(*(unsafe { &i64(data) }))) }
							else {
								return error('Unsupported MySQL field type ${field_types[i]} for V int')
							}
						}
					} $else {
						primitive = *(unsafe { &int(data) })
					}
				}
				orm.serial {
					primitive = *(unsafe { &int(data) })
				}
				orm.type_idx['i64'] {
					primitive = *(unsafe { &i64(data) })
				}
				orm.type_idx['u8'] {
					primitive = *(unsafe { &u8(data) })
				}
				orm.type_idx['u16'] {
					primitive = *(unsafe { &u16(data) })
				}
				orm.type_idx['u32'] {
					primitive = *(unsafe { &u32(data) })
				}
				orm.type_idx['u64'] {
					primitive = *(unsafe { &u64(data) })
				}
				orm.type_idx['f32'] {
					primitive = *(unsafe { &f32(data) })
				}
				orm.type_idx['f64'] {
					primitive = *(unsafe { &f64(data) })
				}
				orm.type_idx['bool'] {
					primitive = *(unsafe { &bool(data) })
				}
				orm.type_string {
					primitive = unsafe { cstring_to_vstring(&char(data)) }
				}
				orm.time_ {
					match field_types[i] {
						.type_long {
							timestamp := int(*(unsafe { &i32(data) }))
							primitive = time.unix(timestamp)
						}
						.type_datetime, .type_timestamp {
							primitive = time.parse(unsafe { cstring_to_vstring(&char(data)) })!
						}
						else {}
					}
				}
				orm.enum_ {
					// V's ORM stores enums in a `BIGINT` column, but a native MySQL
					// `ENUM(...)` column returns the label of the value instead. Pass
					// such a label on unchanged, so that the ORM can match it against
					// the names of the enum values.
					primitive = match field_types[i] {
						.type_string, .type_var_string, .type_blob, .type_tiny_blob,
						.type_medium_blob, .type_long_blob {
							orm.Primitive(unsafe { cstring_to_vstring(&char(data)) })
						}
						else {
							orm.Primitive(*(unsafe { &i64(data) }))
						}
					}
				}
				else {
					return error('Unknown type ${types[i]}')
				}
			}
		} else {
			primitive = orm.Null{}
		}
		result << primitive
	}

	return result
}

fn decimal_string_to_primitive(value string, typ int) !orm.Primitive {
	return match typ {
		orm.type_idx['i8'] {
			orm.Primitive(strconv.atoi8(value)!)
		}
		orm.type_idx['i16'] {
			orm.Primitive(strconv.atoi16(value)!)
		}
		orm.type_idx['int'], orm.serial {
			orm.Primitive(strconv.atoi(value)!)
		}
		orm.type_idx['i64'], orm.enum_ {
			orm.Primitive(strconv.atoi64(value)!)
		}
		orm.type_idx['u8'] {
			orm.Primitive(strconv.atou8(value)!)
		}
		orm.type_idx['u16'] {
			orm.Primitive(strconv.atou16(value)!)
		}
		orm.type_idx['u32'] {
			orm.Primitive(strconv.atou32(value)!)
		}
		orm.type_idx['u64'] {
			orm.Primitive(strconv.atou64(value)!)
		}
		orm.type_idx['f32'] {
			orm.Primitive(f32(strconv.atof64(value)!))
		}
		orm.type_idx['f64'] {
			orm.Primitive(strconv.atof64(value)!)
		}
		else {
			return error('Unknown decimal target type ${typ}')
		}
	}
}

// mysql_type_from_v converts the V type to the corresponding MySQL type.
fn mysql_type_from_v(typ int) !string {
	sql_type := match typ {
		orm.type_idx['i8'], orm.type_idx['u8'] {
			'TINYINT'
		}
		orm.type_idx['i16'], orm.type_idx['u16'] {
			'SMALLINT'
		}
		orm.type_idx['int'] {
			$if new_int ?&& x64 {
				'BIGINT'
			} $else {
				'INT'
			}
		}
		orm.type_idx['u32'] {
			'INT'
		}
		orm.time_ {
			'DATETIME'
		}
		orm.type_idx['i64'], orm.type_idx['u64'], orm.enum_ {
			'BIGINT'
		}
		orm.type_idx['f32'] {
			'FLOAT'
		}
		orm.type_idx['f64'] {
			'DOUBLE'
		}
		orm.type_string {
			'TEXT'
		}
		orm.serial {
			'SERIAL'
		}
		orm.type_idx['bool'] {
			'BOOLEAN'
		}
		else {
			return error('Unknown type ${typ}')
		}
	}

	return sql_type
}

// convert_query_data_to_primitives converts the `data` representing the `QueryData`
// into an array of `Primitive`.
fn (db DB) convert_query_data_to_primitives(table string, data orm.QueryData) ![]orm.Primitive {
	mut column_type_map := db.get_table_column_type_map(table)!
	mut converted_data := []orm.Primitive{}
	if data.fields.len == 0 {
		return converted_data
	}

	for i, primitive in data.data {
		field := data.fields[i % data.fields.len]
		if primitive is time.Time {
			if column_type_map[field.to_lower()] in ['datetime', 'timestamp'] {
				converted_data << orm.Primitive(primitive.str())
			} else {
				converted_data << primitive
			}
		} else {
			converted_data << primitive
		}
	}

	return converted_data
}

// get_table_column_type_map returns a map where the key represents the column name,
// and the value represents its data type.
// Column names and data types are normalized to lowercase so temporal detection
// does not depend on server casing. The table name itself is matched exactly:
// on case-sensitive installations (lower_case_table_names=0) `Events` and
// `events` can coexist, and LOWER(TABLE_NAME) would collapse both into one entry.
fn (db DB) get_table_column_type_map(table string) !map[string]string {
	data_type_query := "SELECT COLUMN_NAME, DATA_TYPE FROM INFORMATION_SCHEMA.COLUMNS WHERE TABLE_NAME = '${table}'"
	mut column_type_map := map[string]string{}
	results := db.query(data_type_query)!

	for row in results.rows() {
		column_type_map[row.vals[0].to_lower()] = row.vals[1].to_lower()
	}

	unsafe { results.free() }

	return column_type_map
}
