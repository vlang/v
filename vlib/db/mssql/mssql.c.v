module mssql

pub struct Connection {
mut:
	henv C.SQLHENV = C.SQLHENV(C.SQL_NULL_HENV) // Environment
	hdbc C.SQLHDBC = C.SQLHDBC(C.SQL_NULL_HDBC) // Connection handle
	// last_insert_id holds the identity captured by the last INSERT batch on
	// this connection. SCOPE_IDENTITY() is scoped to its batch, so it is read
	// back in the same batch that ran the INSERT (see exec).
	last_insert_id int
pub mut:
	conn_str string
}

// connect opens an ODBC connection and releases allocated handles on failure.
pub fn (mut conn Connection) connect(conn_str string) !bool {
	mut connected := false
	defer {
		if !connected {
			conn.close()
		}
	}
	conn_str_c := &C.SQLCHAR(conn_str.str)
	mut retcode := C.SQLRETURN(C.SQL_SUCCESS)
	// Allocate environment handle
	retcode = C.SQLAllocHandle(C.SQLSMALLINT(C.SQL_HANDLE_ENV), C.SQLHANDLE(C.SQL_NULL_HANDLE),
		&C.SQLHANDLE(&conn.henv))
	check_error(retcode, 'SQLAllocHandle(SQL_HANDLE_ENV)', C.SQLHANDLE(conn.henv),
		C.SQLSMALLINT(C.SQL_HANDLE_ENV))!

	// Set the ODBC version environment attribute
	retcode = C.SQLSetEnvAttr(conn.henv, C.SQLINTEGER(C.SQL_ATTR_ODBC_VERSION),
		C.SQLPOINTER(C.SQL_OV_ODBC3), C.SQLINTEGER(0))
	check_error(retcode, 'SQLSetEnvAttr(SQL_ATTR_ODBC_VERSION)', C.SQLHANDLE(conn.henv),
		C.SQLSMALLINT(C.SQL_HANDLE_ENV))!

	// Allocate connection handle
	retcode = C.SQLAllocHandle(C.SQLSMALLINT(C.SQL_HANDLE_DBC), C.SQLHANDLE(conn.henv),
		&C.SQLHANDLE(&conn.hdbc))
	check_error(retcode, 'SQLAllocHandle(SQL_HANDLE_DBC)', C.SQLHANDLE(conn.hdbc),
		C.SQLSMALLINT(C.SQL_HANDLE_DBC))!

	// Set login timeout to 5 seconds
	retcode = C.SQLSetConnectAttr(conn.hdbc, C.SQLINTEGER(C.SQL_LOGIN_TIMEOUT), C.SQLPOINTER(5),
		C.SQLINTEGER(0))
	check_error(retcode, 'SQLSetConnectAttr(SQL_LOGIN_TIMEOUT)', C.SQLHANDLE(conn.hdbc),
		C.SQLSMALLINT(C.SQL_HANDLE_DBC))!

	// Connect to data source
	mut outstr := [1024]char{}
	mut outstrlen := C.SQLSMALLINT(0)
	retcode = C.SQLDriverConnect(conn.hdbc, C.SQLHWND(0), conn_str_c, C.SQLSMALLINT(C.SQL_NTS),
		&C.SQLCHAR(&outstr[0]), C.SQLSMALLINT(sizeof(outstr)), &outstrlen,
		C.SQLUSMALLINT(C.SQL_DRIVER_NOPROMPT))
	check_error(retcode, 'SQLDriverConnect()', C.SQLHANDLE(conn.hdbc),
		C.SQLSMALLINT(C.SQL_HANDLE_DBC))!
	conn.conn_str = conn_str
	connected = true
	return true
}

// close - closes the connection.
pub fn (mut conn Connection) close() {
	// Connection
	if conn.hdbc != C.SQLHDBC(C.SQL_NULL_HDBC) {
		C.SQLDisconnect(conn.hdbc)
		C.SQLFreeHandle(C.SQLSMALLINT(C.SQL_HANDLE_DBC), C.SQLHANDLE(conn.hdbc))
		conn.hdbc = C.SQLHDBC(C.SQL_NULL_HDBC)
	}
	// Environment
	if conn.henv != C.SQLHENV(C.SQL_NULL_HENV) {
		C.SQLFreeHandle(C.SQLSMALLINT(C.SQL_HANDLE_ENV), C.SQLHANDLE(conn.henv))
		conn.henv = C.SQLHENV(C.SQL_NULL_HENV)
	}
}

// query executes a sql query without parameters
pub fn (mut conn Connection) query(q string) !Result {
	return conn.exec(q, [])
}

// is_insert_stmt reports whether q is a plain INSERT batch that returns no
// rows. Leading whitespace and case are ignored. Batches with an OUTPUT
// clause are excluded: they already return rows, which exec passes through
// unchanged.
fn is_insert_stmt(q string) bool {
	upper := q.trim_space().to_upper()
	if !upper.starts_with('INSERT') {
		return false
	}
	return !has_output_clause(q)
}

// has_output_clause reports whether q contains a T-SQL OUTPUT clause, which
// returns rows to the caller whatever the output list holds
// (OUTPUT INSERTED.*, OUTPUT $action, OUTPUT UPPER(INSERTED.name), ...).
// Detection is token-based: matching is case-insensitive, and string
// literals, quoted identifiers and comments are skipped, so data like
// 'output inserted' is not mistaken for a clause.
fn has_output_clause(q string) bool {
	upper := q.to_upper()
	mut i := 0
	for i < upper.len {
		c := upper[i]
		if c == `'` {
			// Skip string literals; '' is an escaped quote.
			i++
			for i < upper.len {
				if upper[i] == `'` {
					if i + 1 < upper.len && upper[i + 1] == `'` {
						i += 2
						continue
					}
					i++
					break
				}
				i++
			}
			continue
		}
		if c == `-` && i + 1 < upper.len && upper[i + 1] == `-` {
			// Line comment.
			for i < upper.len && upper[i] != `\n` {
				i++
			}
			continue
		}
		if c == `/` && i + 1 < upper.len && upper[i + 1] == `*` {
			// Block comment; T-SQL allows nesting.
			mut depth := 0
			for i < upper.len {
				if upper[i] == `/` && i + 1 < upper.len && upper[i + 1] == `*` {
					depth++
					i += 2
					continue
				}
				if upper[i] == `*` && i + 1 < upper.len && upper[i + 1] == `/` {
					depth--
					i += 2
					if depth == 0 {
						break
					}
					continue
				}
				i++
			}
			continue
		}
		if c == `"` || c == `[` {
			// Skip quoted identifiers like "output" or [inserted]. The closing
			// delimiter is escaped by doubling it: ]] or "".
			close := if c == `"` { `"` } else { `]` }
			i++
			for i < upper.len {
				if upper[i] == close {
					if i + 1 < upper.len && upper[i + 1] == close {
						i += 2
						continue
					}
					i++
					break
				}
				i++
			}
			continue
		}
		if c == `_` || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`) {
			mut j := i + 1
			for j < upper.len {
				d := upper[j]
				if d == `_` || (d >= `A` && d <= `Z`) || (d >= `0` && d <= `9`) {
					j++
				} else {
					break
				}
			}
			if upper[i..j] == 'OUTPUT' {
				// A bare trailing OUTPUT carries no expression list and is not
				// a row-returning clause.
				mut k := j
				for k < upper.len
					&& (upper[k] == ` ` || upper[k] == `\t` || upper[k] == `\r` || upper[k] == `\n`) {
					k++
				}
				if k < upper.len && upper[k] != `;` {
					return true
				}
			}
			i = j
			continue
		}
		i++
	}
	return false
}

// insert_batch_query appends a same-batch identity lookup to an INSERT so the
// generated id can be read back before the batch (scope) ends. The appended
// lookup takes no parameters, so the bind count of the batch is unchanged.
fn insert_batch_query(q string) string {
	return '${q}\n; SELECT SCOPE_IDENTITY() AS v_insert_identity'
}

// exec executes a sql query, binding one value per `?` marker. A none value is
// bound as SQL NULL. The values stay alive until the statement has executed.
pub fn (mut conn Connection) exec(q string, params []?string) !Result {
	return conn.exec_with_pagination(q, params, 0)
}

fn (mut conn Connection) exec_with_pagination(q string, params []?string, pagination_params int) !Result {
	mut hstmt := new_hstmt(conn.hdbc)!
	defer {
		hstmt.close()
	}

	capture_id := is_insert_stmt(q)
	batch_q := if capture_id { insert_batch_query(q) } else { q }

	has_result := if params.len > 0 {
		hstmt.prepare(batch_q)!
		// Preallocate the indicator storage before binding: ODBC retains each
		// indicator address until SQLExecute, so the array must not move while
		// binds are handed out.
		hstmt.reserve_param_indicators(params.len)
		for i, param in params {
			hstmt.bind_parameter(i + 1, param, i >= params.len - pagination_params)!
		}
		hstmt.execute()!
	} else {
		hstmt.exec(batch_q)!
	}
	if !has_result {
		if capture_id {
			conn.last_insert_id = 0
		}
		return Result{}
	}

	affected := hstmt.retrieve_affected_rows()!

	if capture_id {
		// Read the identity from the same batch (scope) that ran the INSERT,
		// then report the INSERT result shape callers already expect: no rows.
		// A separate `SELECT SCOPE_IDENTITY()` batch would see NULL because a
		// new batch is a new scope.
		conn.last_insert_id = 0
		conn.last_insert_id = hstmt.read_insert_identity()!
		return Result{
			names:             []string{}
			rows:              []Row{}
			num_rows_affected: affected
		}
	}

	hstmt.prepare_read()!
	names := hstmt.read_column_names()!
	rows := hstmt.read_rows()!

	return Result{
		names:             names
		rows:              rows
		num_rows_affected: affected
	}
}

// last_id returns the identity value captured by the last INSERT batch on this
// connection, or zero when no INSERT has produced one yet.
pub fn (mut conn Connection) last_id() int {
	return conn.last_insert_id
}

// check_error checks odbc return code and extract error string if available
fn check_error(e C.SQLRETURN, s string, h C.SQLHANDLE, t C.SQLSMALLINT) ! {
	if e != C.SQLRETURN(C.SQL_SUCCESS) && e != C.SQLRETURN(C.SQL_SUCCESS_WITH_INFO) {
		err_str := extract_error(s, h, t)
		return error(err_str)
	}
}

// extract_error extracts error string from odbc
fn extract_error(fnName string, handle C.SQLHANDLE, tp C.SQLSMALLINT) string {
	mut err_str := fnName
	mut i := 0
	mut native_error := C.SQLINTEGER(0)
	mut sql_state := [7]char{}
	mut message_text := [256]char{}
	mut text_length := C.SQLSMALLINT(0)
	mut ret := C.SQLRETURN(C.SQL_SUCCESS)

	for ret == C.SQLRETURN(C.SQL_SUCCESS) {
		i++
		ret = C.SQLGetDiagRec(tp, handle, C.SQLSMALLINT(i), &C.SQLCHAR(&sql_state[0]),
			&native_error, &C.SQLCHAR(&message_text[0]), C.SQLSMALLINT(sizeof(message_text)),
			&text_length)

		// add driver error string
		if ret == C.SQLRETURN(C.SQL_SUCCESS) || ret == C.SQLRETURN(C.SQL_SUCCESS_WITH_INFO) {
			unsafe {
				state_str := (&sql_state[0]).vstring()
				native_error_code := int(native_error)
				txt_str := (&message_text[0]).vstring()
				err_str += '\n\todbc=${state_str}:${i}:${native_error_code}:${txt_str}'
			}
		}
	}
	return err_str
}
