module mssql

pub struct Connection {
mut:
	henv C.SQLHENV = C.SQLHENV(C.SQL_NULL_HENV) // Environment
	hdbc C.SQLHDBC = C.SQLHDBC(C.SQL_NULL_HDBC) // Connection handle
	// last_insert_id holds the identity value captured in the same batch as
	// the last INSERT. SCOPE_IDENTITY() is scoped to the batch, so a separate
	// `SELECT SCOPE_IDENTITY()` query would run in a new scope and return NULL.
	last_insert_id int
pub mut:
	conn_str string
}

// connect to db
pub fn (mut conn Connection) connect(conn_str string) !bool {
	conn_str_c := unsafe { &C.SQLCHAR(conn_str.str) }
	mut retcode := C.SQLRETURN(C.SQL_SUCCESS)
	// Allocate environment handle
	retcode = C.SQLAllocHandle(C.SQLSMALLINT(C.SQL_HANDLE_ENV), C.SQLHANDLE(C.SQL_NULL_HANDLE),
		unsafe { &C.SQLHANDLE(&conn.henv) })
	check_error(retcode, 'SQLAllocHandle(SQL_HANDLE_ENV)', C.SQLHANDLE(conn.henv),
		C.SQLSMALLINT(C.SQL_HANDLE_ENV))!

	// Set the ODBC version environment attribute
	retcode = C.SQLSetEnvAttr(conn.henv, C.SQLINTEGER(C.SQL_ATTR_ODBC_VERSION),
		C.SQLPOINTER(C.SQL_OV_ODBC3), C.SQLINTEGER(0))
	check_error(retcode, 'SQLSetEnvAttr(SQL_ATTR_ODBC_VERSION)', C.SQLHANDLE(conn.henv),
		C.SQLSMALLINT(C.SQL_HANDLE_ENV))!

	// Allocate connection handle
	retcode = C.SQLAllocHandle(C.SQLSMALLINT(C.SQL_HANDLE_DBC), C.SQLHANDLE(conn.henv),
		unsafe { &C.SQLHANDLE(&conn.hdbc) })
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

// is_insert_statement reports whether q is an INSERT statement, ignoring
// leading whitespace and case.
fn is_insert_statement(q string) bool {
	trimmed := q.trim_space()
	if trimmed.len < 6 {
		return false
	}
	if trimmed[0..6].to_lower() != 'insert' {
		return false
	}
	if trimmed.len == 6 {
		return true
	}
	c := trimmed[6]
	return c == ` ` || c == `\t` || c == `\r` || c == `\n` || c == `(` || c == `;`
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

// is_identity_insert reports whether exec takes the identity-capture path
// for q: a plain INSERT batch that returns no rows. Batches with an OUTPUT
// clause already return rows, which exec passes through unchanged.
fn is_identity_insert(q string) bool {
	return is_insert_statement(q) && !has_output_clause(q)
}

// identity_batch_query appends an identity retrieval to an INSERT so the
// identity is captured in the same batch (scope) as the INSERT itself.
fn identity_batch_query(q string) string {
	return q + '; SELECT SCOPE_IDENTITY()'
}

// exec_batch_query returns the exact text exec sends to ODBC for q. Row
// returning batches (OUTPUT) run unchanged so their result set is preserved;
// only a plain INSERT gets the identity retrieval appended.
fn exec_batch_query(q string) string {
	if is_identity_insert(q) {
		return identity_batch_query(q)
	}
	return q
}

// exec executes a sql query, binding one value per `?` marker. A none value is
// bound as SQL NULL. The values stay alive until the statement has executed.
// For INSERT statements the identity value is captured from the same batch
// and retained for last_id().
pub fn (mut conn Connection) exec(q string, params []?string) !Result {
	is_insert := is_identity_insert(q)
	batch_q := exec_batch_query(q)
	mut hstmt := new_hstmt(conn.hdbc)!
	defer {
		hstmt.close()
	}

	if params.len > 0 {
		// Allocate the full indicator buffer before binding: ODBC retains the
		// bound addresses until SQLExecute, so growing the array between
		// binds would invalidate earlier pointers.
		hstmt.reserve_params(params.len)
		hstmt.prepare(batch_q)!
		for i, param in params {
			hstmt.bind_parameter(i + 1, param)!
		}
		hstmt.execute()!
	} else {
		hstmt.exec(batch_q)!
	}

	affected := hstmt.retrieve_affected_rows()!

	if is_insert {
		conn.last_insert_id = hstmt.read_identity() or { 0 }
		return Result{
			names:             []
			rows:              []
			num_rows_affected: affected
		}
	}
	conn.last_insert_id = 0

	hstmt.prepare_read()!
	names := hstmt.read_column_names()!
	rows := hstmt.read_rows()!

	return Result{
		names:             names
		rows:              rows
		num_rows_affected: affected
	}
}

// last_id returns the identity value captured by the last INSERT executed
// through exec on this connection, or zero when the last statement was not
// an insert.
pub fn (conn Connection) last_id() int {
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
