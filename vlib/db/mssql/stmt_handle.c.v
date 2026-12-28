module mssql

// HStmt is handle for sql statement
struct HStmt {
mut:
	// db connection reference. Owner is Connection struct.
	hdbc C.SQLHDBC = C.SQLHDBC(C.SQL_NULL_HDBC)
	// statement handle
	hstmt C.SQLHSTMT = C.SQLHSTMT(C.SQL_NULL_HSTMT)
	// fields used for computation
	column_count int = -1
	// length/null indicators for bound parameters. Kept on the handle because ODBC
	// retains the pointers until SQLExecute(), which may happen after
	// bind_parameter returns.
	param_indicators []i64
}

// new_hstmt constructs a new statement handle
fn new_hstmt(hdbc C.SQLHDBC) !HStmt {
	mut retcode := C.SQLRETURN(C.SQL_SUCCESS)
	mut hstmt := C.SQLHSTMT(C.SQL_NULL_HSTMT)
	// Allocate statement handle
	retcode = C.SQLAllocHandle(C.SQLSMALLINT(C.SQL_HANDLE_STMT), C.SQLHANDLE(hdbc),
		&C.SQLHANDLE(&hstmt))
	check_error(retcode, 'SQLAllocHandle(SQL_HANDLE_STMT)', C.SQLHANDLE(hstmt),
		C.SQLSMALLINT(C.SQL_HANDLE_STMT))!

	return HStmt{
		hdbc:  hdbc
		hstmt: hstmt
	}
}

// close the statement handle
fn (mut h HStmt) close() {
	// Deallocate handle
	if h.hstmt != C.SQLHSTMT(C.SQL_NULL_HSTMT) {
		C.SQLFreeStmt(h.hstmt, C.SQLUSMALLINT(C.SQL_RESET_PARAMS))
		// check error code?
		C.SQLFreeHandle(C.SQLSMALLINT(C.SQL_HANDLE_STMT), C.SQLHANDLE(h.hstmt))
		h.hstmt = C.SQLHSTMT(C.SQL_NULL_HSTMT)
	}
}

// exec executes a Sql statement. Result is stored in odbc driver, and not yet read.
fn (h HStmt) exec(sql_ string) ! {
	retcode := C.SQLExecDirect(h.hstmt, sql_.str, C.SQLINTEGER(C.SQL_NTS))
	check_error(retcode, 'SQLExecDirect()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
}

// prepare compiles a statement that has parameter markers.
fn (h HStmt) prepare(sql_ string) ! {
	retcode := C.SQLPrepare(h.hstmt, sql_.str, C.SQLINTEGER(C.SQL_NTS))
	check_error(retcode, 'SQLPrepare()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
}

// reserve_param_indicators preallocates indicator storage for n parameters.
// ODBC retains every indicator address handed to SQLBindParameter until
// SQLExecute runs, so all storage must exist before the first bind: growing
// the array per bind would move it and leave ODBC with dangling pointers.
fn (mut h HStmt) reserve_param_indicators(n int) {
	if h.param_indicators.len < n {
		h.param_indicators = []i64{len: n}
	}
}

// bind_parameter binds one 1-based parameter marker. A none value is bound as SQL NULL.
fn (mut h HStmt) bind_parameter(index int, value ?string, is_row_count bool) ! {
	if h.param_indicators.len < index {
		h.param_indicators << []i64{len: index - h.param_indicators.len}
	}
	mut value_ptr := C.SQLPOINTER(0)
	mut column_size := C.SQLULEN(0)
	mut buffer_length := C.SQLLEN(0)
	if v := value {
		value_ptr = C.SQLPOINTER(v.str)
		column_size = C.SQLULEN(v.len + 1)
		buffer_length = C.SQLLEN(v.len + 1)
		h.param_indicators[index - 1] = i64(v.len)
	} else {
		// SQL_NULL_DATA tells the driver to ignore value_ptr and store NULL.
		h.param_indicators[index - 1] = i64(C.SQL_NULL_DATA)
	}
	// SQL Server requires integer OFFSET and FETCH parameters. Let ODBC convert
	// the existing character buffer to a signed 64-bit integer on execution.
	sql_type := if is_row_count { C.SQL_BIGINT } else { C.SQL_WVARCHAR }
	if is_row_count {
		column_size = C.SQLULEN(19)
	}
	retcode := C.SQLBindParameter(h.hstmt, C.SQLUSMALLINT(index),
		C.SQLSMALLINT(C.SQL_PARAM_INPUT), C.SQLSMALLINT(C.SQL_C_CHAR),
		C.SQLSMALLINT(sql_type), column_size, C.SQLSMALLINT(0), value_ptr, buffer_length,
		voidptr(&h.param_indicators[index - 1]))
	check_error(retcode, 'SQLBindParameter()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
}

// more_results advances to the next result set of a multi-statement batch.
// It returns false when no result set remains.
fn (h HStmt) more_results() !bool {
	retcode := C.SQLMoreResults(h.hstmt)
	if retcode == C.SQLRETURN(C.SQL_NO_DATA) {
		return false
	}
	check_error(retcode, 'SQLMoreResults()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
	return true
}

// PreparedStmt is a statement compiled once on a Connection. It keeps its
// statement handle until close and rebinds parameters for each execution.
pub struct PreparedStmt {
mut:
	hstmt       HStmt = HStmt{}
	param_count int
	closed      bool
}

// prepare compiles q on the connection. `?` marks each parameter. The returned
// statement belongs to this connection and must be closed before it.
pub fn (mut conn Connection) prepare(q string) !PreparedStmt {
	mut hstmt := new_hstmt(conn.hdbc)!
	hstmt.prepare(q) or {
		hstmt.close()
		return err
	}
	mut param_count := C.SQLSMALLINT(0)
	retcode := C.SQLNumParams(hstmt.hstmt, &param_count)
	check_error(retcode, 'SQLNumParams()', C.SQLHANDLE(hstmt.hstmt),
		C.SQLSMALLINT(C.SQL_HANDLE_STMT)) or {
		hstmt.close()
		return err
	}
	return PreparedStmt{
		hstmt:       hstmt
		param_count: int(param_count)
	}
}

// exec runs the prepared statement, binding one value per `?` marker in order.
// A none value is bound as SQL NULL. The values stay alive until the statement
// has executed.
pub fn (mut stmt PreparedStmt) exec(params []?string) !Result {
	if stmt.closed {
		return error('mssql: prepared statement is closed')
	}
	if params.len != stmt.param_count {
		return error('mssql: prepared statement expects ${stmt.param_count} parameter(s), got ${params.len}')
	}
	// Parameter and result bindings outlive SQLExecute until explicitly
	// released. Reset them even after a failed bind, fetch or later result.
	defer {
		C.SQLFreeStmt(stmt.hstmt.hstmt, C.SQLUSMALLINT(C.SQL_CLOSE))
		C.SQLFreeStmt(stmt.hstmt.hstmt, C.SQLUSMALLINT(C.SQL_UNBIND))
		C.SQLFreeStmt(stmt.hstmt.hstmt, C.SQLUSMALLINT(C.SQL_RESET_PARAMS))
	}
	stmt.hstmt.reserve_param_indicators(params.len)
	for i, param in params {
		stmt.hstmt.bind_parameter(i + 1, param, false)!
	}
	retcode := C.SQLExecute(stmt.hstmt.hstmt)
	// ODBC 3 returns SQL_NO_DATA when a searched update or delete affects
	// no rows. In that case there is no open cursor to read or row count to query.
	if retcode == C.SQLRETURN(C.SQL_NO_DATA) {
		return Result{
			num_rows_affected: 0
		}
	}
	check_error(retcode, 'SQLExecute()', C.SQLHANDLE(stmt.hstmt.hstmt),
		C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
	affected := stmt.hstmt.retrieve_affected_rows()!
	stmt.hstmt.prepare_read()!
	names := stmt.hstmt.read_column_names()!
	rows := stmt.hstmt.read_rows()!
	// SQLMoreResults discards unread rows. Consume all statuses to report
	// errors later in the batch without binding any later result columns.
	for stmt.hstmt.more_results()! {
	}
	return Result{
		names:             names
		rows:              rows
		num_rows_affected: affected
	}
}

// close releases the statement handle. It is idempotent.
pub fn (mut stmt PreparedStmt) close() {
	if stmt.closed {
		return
	}
	stmt.closed = true
	stmt.hstmt.close()
}

// read_insert_identity skips row counts and any trigger results. With NOCOUNT ON
// the first result can already contain the identity.
fn (mut h HStmt) read_insert_identity() !int {
	mut identity := 0
	for {
		h.column_count = h.retrieve_column_count()!
		if h.column_count == 1 && h.read_column_names()! == ['v_insert_identity'] {
			h.prepare_read()!
			rows := h.read_rows()!
			if rows.len > 0 && !rows[0].is_null(0) {
				identity = rows[0].val(0).int()
			}
		}
		if !h.more_results()! {
			break
		}
	}
	return identity
}

// indicator_is_null reports whether an indicator cell holds SQL_NULL_DATA.
// The cell is read back through the real SQLLEN width: on 32-bit targets the
// driver writes only four bytes, so comparing the whole i64 cell with -1
// would miss NULLs (the zeroed high half stays 0).
fn indicator_is_null(cell i64) bool {
	$if x64 {
		return cell == i64(C.SQL_NULL_DATA)
	} $else {
		return indicator_is_null_32(cell)
	}
}

// indicator_is_null_32 reads the low 32 bits of a cell, matching a 32-bit
// SQLLEN write into a zeroed eight-byte cell (little-endian).
fn indicator_is_null_32(cell i64) bool {
	return i32(cell & 0xffff_ffff) == i32(C.SQL_NULL_DATA)
}

// execute runs a previously prepared statement with its bound parameters.
fn (h HStmt) execute() ! {
	retcode := C.SQLExecute(h.hstmt)
	check_error(retcode, 'SQLExecute()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
}

// retrieve_affected_rows returns number of rows affected/modified by the last operation. -1 if not applicable.
fn (h HStmt) retrieve_affected_rows() !int {
	count_ret := C.SQLLEN(0)
	// SQLLEN is pointer-wide; bypass the adapter for 32-bit C int out-parameters.
	retcode := C.SQLRowCount(h.hstmt, voidptr(&count_ret))
	check_error(retcode, 'SQLRowCount()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
	return int(count_ret)
}

fn (h HStmt) retrieve_column_count() !int {
	mut retcode := C.SQLRETURN(C.SQL_SUCCESS)
	col_count_buff := C.SQLSMALLINT(0)
	retcode = C.SQLNumResultCols(h.hstmt, &col_count_buff)
	check_error(retcode, 'SQLNumResultCols()', C.SQLHANDLE(h.hstmt),
		C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
	return int(col_count_buff)
}

fn (h HStmt) read_column_names() ![]string {
	if h.column_count <= 0 {
		return []string{}
	}
	mut names := []string{cap: h.column_count}
	for i := 0; i < h.column_count; i++ {
		mut name_buf := [256]char{}
		mut name_len := C.SQLSMALLINT(0)
		mut data_type := C.SQLSMALLINT(0)
		mut column_size := C.SQLULEN(0)
		mut decimal_digits := C.SQLSMALLINT(0)
		mut nullable := C.SQLSMALLINT(0)
		retcode := C.SQLDescribeCol(h.hstmt, C.SQLUSMALLINT(i + 1), &C.SQLCHAR(&name_buf[0]),
			C.SQLSMALLINT(name_buf.len), &name_len, &data_type, &column_size, &decimal_digits,
			&nullable)
		check_error(retcode, 'SQLDescribeCol()', C.SQLHANDLE(h.hstmt),
			C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
		names << unsafe { (&name_buf[0]).vstring() }
	}
	return names
}

// SQLGetData reads unbound columns in order. SQL_DESC_LENGTH counts characters,
// and can be zero for MAX types, so it cannot size an SQL_C_CHAR byte buffer.
fn (mut h HStmt) prepare_read() ! {
	h.column_count = h.retrieve_column_count()!
}

fn (h HStmt) read_cell(column int, mut buf []u8) !(string, bool) {
	mut data := []u8{}
	for {
		// Mark unused bytes so the last NUL is the driver's terminator, even
		// when a short UTF-8 chunk contains embedded NULs. buf is a byte slice.
		unsafe { vmemset(buf.data, 1, buf.len) }
		length := C.SQLLEN(0)
		ret := C.SQLGetData(h.hstmt, C.SQLUSMALLINT(column), C.SQLSMALLINT(C.SQL_C_CHAR),
			C.SQLPOINTER(buf.data), C.SQLLEN(buf.len), voidptr(&length))
		if ret == C.SQLRETURN(C.SQL_NO_DATA) {
			return data.bytestr(), false
		}
		check_error(ret, 'SQLGetData()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
		if indicator_is_null(i64(length)) {
			return '', true
		}
		// On truncation the indicator describes the remaining value before the
		// call, not the number of bytes copied. Drivers may stop before a rune.
		more := ret == C.SQLRETURN(C.SQL_SUCCESS_WITH_INFO)
			&& (length == C.SQLLEN(C.SQL_NO_TOTAL) || i64(length) >= buf.len)
		n := if i64(length) < 0 || i64(length) >= buf.len { buf.last_index(0) } else { int(length) }
		if n < 0 {
			return error('mssql: unterminated SQLGetData text buffer')
		}
		if !more && data.len == 0 {
			return buf[..n].bytestr(), false
		}
		data << buf[..n]
		if !more {
			return data.bytestr(), false
		}
		if n == 0 {
			return error('mssql: SQLGetData returned no bytes for a truncated column')
		}
	}
}

// fetch all rows
fn (h HStmt) read_rows() ![]Row {
	mut res := []Row{}
	if h.column_count <= 0 {
		return res
	}
	mut buf := []u8{len: 4097}
	for {
		retcode := C.SQLFetch(h.hstmt)
		if retcode == C.SQLRETURN(C.SQL_NO_DATA) {
			break
		}
		check_error(retcode, 'SQLFetch()', C.SQLHANDLE(h.hstmt), C.SQLSMALLINT(C.SQL_HANDLE_STMT))!
		mut row := Row{ vals: []string{cap: h.column_count} }
		for i in 0 .. h.column_count {
			value, is_null := h.read_cell(i + 1, mut buf)!
			row.vals << value
			if is_null {
				if row.nulls.len == 0 {
					row.nulls = []bool{len: h.column_count}
				}
				row.nulls[i] = true
			}
		}
		res << row
	}
	return res
}
