module sqlite

const sqlite_text = 3
const sqlite_null = 5

fn C.sqlite3_bind_null(&C.sqlite3_stmt, i32) i32
fn C.sqlite3_bind_double(&C.sqlite3_stmt, i32, f64) i32
fn C.sqlite3_bind_int(&C.sqlite3_stmt, i32, i32) i32
fn C.sqlite3_bind_int64(&C.sqlite3_stmt, i32, i64) i32
fn C.sqlite3_bind_text(&C.sqlite3_stmt, i32, &char, i32, voidptr) i32

fn C.sqlite3_exec(&C.sqlite3, &char, voidptr, voidptr, &&char) i32

// Generated table DDL may include a separate CREATE INDEX statement.
fn (db &DB) exec_orm_ddl(query string) ! {
	$if trace_sqlite ? {
		eprintln('> exec_orm_ddl query: "${query}"')
	}
	code := C.sqlite3_exec(db.conn, &char(query.str), 0, 0, 0)
	if code != sqlite_ok {
		return db.error_message(code, query)
	}
}

// Only for V ORM
fn (db &DB) init_stmt(query string) (&C.sqlite3_stmt, int) {
	// println('init_stmt("${query}")')
	stmt := &C.sqlite3_stmt(nil)
	err := C.sqlite3_prepare_v2(db.conn, &char(query.str), query.len, &stmt, 0)
	return stmt, err
}

fn (db &DB) new_init_stmt(query string) !Stmt {
	stmt, err := db.init_stmt(query)
	if err != sqlite_ok {
		return db.error_message(err, query)
	}
	return Stmt{stmt, db}
}

fn (stmt &Stmt) bind_null(idx int) int {
	return C.sqlite3_bind_null(stmt.stmt, idx)
}

fn (stmt &Stmt) bind_int(idx int, v int) int {
	$if new_int ?&& x64 {
		return C.sqlite3_bind_int64(stmt.stmt, idx, i64(v))
	} $else {
		return C.sqlite3_bind_int(stmt.stmt, idx, v)
	}
}

fn (stmt &Stmt) bind_i64(idx int, v i64) int {
	return C.sqlite3_bind_int64(stmt.stmt, idx, v)
}

fn (stmt &Stmt) bind_f64(idx int, v f64) int {
	return C.sqlite3_bind_double(stmt.stmt, idx, v)
}

// SQLITE_TRANSIENT makes SQLite copy the bytes before temporary strings are freed.
fn (stmt &Stmt) bind_text(idx int, s string) int {
	return C.sqlite3_bind_text(stmt.stmt, idx, voidptr(s.str), s.len, voidptr(-1))
}

fn (stmt &Stmt) get_int(idx int) ?int {
	if C.sqlite3_column_type(stmt.stmt, idx) == sqlite_null {
		return none
	} else {
		$if new_int ?&& x64 {
			return int(C.sqlite3_column_int64(stmt.stmt, idx))
		} $else {
			return C.sqlite3_column_int(stmt.stmt, idx)
		}
	}
}

fn (stmt &Stmt) get_i64(idx int) ?i64 {
	if C.sqlite3_column_type(stmt.stmt, idx) == sqlite_null {
		return none
	} else {
		return C.sqlite3_column_int64(stmt.stmt, idx)
	}
}

fn (stmt &Stmt) get_f64(idx int) ?f64 {
	if C.sqlite3_column_type(stmt.stmt, idx) == sqlite_null {
		return none
	} else {
		return C.sqlite3_column_double(stmt.stmt, idx)
	}
}

fn (stmt &Stmt) get_text(idx int) ?string {
	if C.sqlite3_column_type(stmt.stmt, idx) == sqlite_null {
		return none
	} else {
		b := &char(C.sqlite3_column_text(stmt.stmt, idx))
		if b == &char(nil) {
			return ''
		}
		l := C.sqlite3_column_bytes(stmt.stmt, idx)
		return unsafe { b.vstring_with_len(l) }
	}
}

fn (stmt &Stmt) get_column_type(idx int) int {
	return C.sqlite3_column_type(stmt.stmt, idx)
}

fn (stmt &Stmt) get_count() int {
	return C.sqlite3_column_count(stmt.stmt)
}

fn (stmt &Stmt) step() int {
	return C.sqlite3_step(stmt.stmt)
}

fn (stmt &Stmt) orm_step(query string) ! {
	res := stmt.step()
	if res != sqlite_ok && res != sqlite_done && res != sqlite_row {
		return stmt.db.error_message(res, query)
	}
}

fn (stmt &Stmt) finalize() {
	C.sqlite3_finalize(stmt.stmt)
}

fn C.sqlite3_clear_bindings(&C.sqlite3_stmt) i32

// prepare_stmt creates a reusable prepared statement. The caller must close it.
pub fn (db &DB) prepare_stmt(query string) !Stmt {
	return db.new_init_stmt(query)
}

// exec_param_many executes the prepared statement with params and returns all rows.
// Bindings and the statement are reset afterwards, so it can be executed again.
// Empty or comment-only SQL returns no rows.
pub fn (stmt &Stmt) exec_param_many(params []string) ![]Row {
	if stmt.stmt == nil {
		return []Row{}
	}
	defer {
		C.sqlite3_reset(stmt.stmt)
		C.sqlite3_clear_bindings(stmt.stmt)
	}
	for i, param in params {
		code := stmt.bind_text(i + 1, param)
		if code != sqlite_ok {
			return stmt.db.error_message(code, '')
		}
	}
	nr_cols := stmt.get_count()
	mut names := []string{cap: nr_cols}
	for i in 0 .. nr_cols {
		col := &u8(C.sqlite3_column_name(stmt.stmt, i))
		names << if col != nil { unsafe { tos_clone(col) } } else { '' }
	}
	mut rows := []Row{}
	for {
		code := stmt.step()
		if is_error(code) {
			return stmt.db.error_message(code, '')
		}
		if code == sqlite_done {
			break
		}
		mut row := Row{
			names: names.clone()
		}
		for i in 0 .. nr_cols {
			text := stmt.get_text(i) or { '' }
			row.vals << text.clone()
		}
		rows << row
	}
	return rows
}

// close finalizes the prepared statement.
pub fn (stmt &Stmt) close() {
	stmt.finalize()
}
