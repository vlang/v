module db

import db.sqlite

$if db_mysql ? {
	import db.mysql
}
$if db_pg ? {
	import db.pg
	import sync
}
$if db_mssql ? {
	import db.mssql
}

// DriverKind selects the backend used by `open`.
pub enum DriverKind {
	sqlite
	mysql
	pg
	mssql
}

// DriverRow is the normalized row type returned by `Driver` implementations.
pub struct DriverRow {
pub mut:
	vals  []string
	names []string
}

// NullableDriver optionally supplies SQL NULL metadata for plain and parameterized queries.
pub interface NullableDriver {
mut:
	exec_nullable(query string, params []string) ![]NullableRow
}

// NullableRow pairs a legacy row with SQL NULL flags. Missing flags mean non-NULL.
pub struct NullableRow {
	DriverRow
pub:
	nulls []bool
}

// is_null reports whether the driver marked a column as SQL NULL.
pub fn (row NullableRow) is_null(index int) bool {
	return index >= 0 && index < row.vals.len && index < row.nulls.len && row.nulls[index]
}

// val_opt returns none for SQL NULL or a missing column, preserving empty strings.
pub fn (row NullableRow) val_opt(index int) ?string {
	if index < 0 || index >= row.vals.len || row.is_null(index) { return none }
	return row.vals[index]
}

// val returns the value at `index`.
pub fn (row DriverRow) val(index int) string {
	return row.vals[index]
}

// values returns all row values.
pub fn (row DriverRow) values() []string {
	return row.vals.clone()
}

// get_string returns the value for the given column name, or '' if it is missing.
pub fn (row DriverRow) get_string(col_name string) string {
	for i, name in row.names {
		if name == col_name {
			if i < row.vals.len {
				return row.vals[i]
			}
			return ''
		}
	}
	return ''
}

// Driver is the minimal common database connection interface exposed by the
// top-level `db` module. Backend-specific APIs remain available in their
// existing modules.
pub interface Driver {
mut:
	exec(query string) ![]DriverRow
	exec_one(query string) !DriverRow
	exec_param_many(query string, params []string) ![]DriverRow
	validate() !bool
	reset() !
	close() !
}

// DriverConfig contains the common connection fields used by `open`.
//
// SQLite uses `path` or, when empty, `dbname`.
// PostgreSQL/MySQL use the network/user fields. MSSQL also accepts ODBC
// fields such as `conn_str`, `dsn`, `driver`, `server`, `uid`, `pwd`, and
// `options`.
pub struct DriverConfig {
pub:
	kind DriverKind

	path     string
	host     string
	port     int
	user     string
	username string
	password string
	dbname   string

	conn_str string
	dsn      string
	driver   string
	server   string
	uid      string
	pwd      string
	options  map[string]string

	ssl_mode   string
	ssl_key    string
	ssl_cert   string
	ssl_ca     string
	ssl_crl    string
	ssl_capath string
	ssl_cipher string
}

@[heap]
struct SqliteDriver {
mut:
	conn sqlite.DB
}

// open creates a normalized database driver for the selected backend.
//
// SQLite support is available by default. PostgreSQL, MySQL, and MSSQL are
// compiled in only when `-d db_pg`, `-d db_mysql`, or `-d db_mssql` is used,
// avoiding unconditional dependencies on their C client libraries.
pub fn open(config DriverConfig) !&Driver {
	match config.kind {
		.sqlite {
			return open_sqlite(config)!
		}
		.mysql {
			$if db_mysql ? {
				return open_mysql(config)!
			} $else {
				return error('db: mysql driver support is not compiled in; rebuild with `-d db_mysql`')
			}
		}
		.pg {
			$if db_pg ? {
				return open_pg(config)!
			} $else {
				return error('db: pg driver support is not compiled in; rebuild with `-d db_pg`')
			}
		}
		.mssql {
			$if db_mssql ? {
				return open_mssql(config)!
			} $else {
				return error('db: mssql driver support is not compiled in; rebuild with `-d db_mssql`')
			}
		}
	}
}

// open_direct creates one raw, unpooled connection. It is the explicit escape
// hatch for callers that need a single `Driver`: it is a thin alias for `open`
// and keeps that function's behavior and return type unchanged. Prefer
// open_pooled or open_named unless you specifically need one connection.
pub fn open_direct(config DriverConfig) !&Driver {
	return open(config)
}

fn open_sqlite(config DriverConfig) !&Driver {
	path := if config.path != '' { config.path } else { config.dbname }
	if path == '' {
		return error('db: sqlite driver requires DriverConfig.path or DriverConfig.dbname')
	}
	conn := sqlite.connect(path)!
	mut driver := &SqliteDriver{
		conn: conn
	}
	return driver
}

fn sqlite_row_to_row(row sqlite.Row) DriverRow {
	return DriverRow{
		vals:  row.vals.clone()
		names: row.names.clone()
	}
}

fn sqlite_rows_to_rows(rows []sqlite.Row) []DriverRow {
	mut normalized := []DriverRow{cap: rows.len}
	for row in rows {
		normalized << sqlite_row_to_row(row)
	}
	return normalized
}

fn (mut driver SqliteDriver) exec(query string) ![]DriverRow {
	return sqlite_rows_to_rows(driver.conn.exec(query)!)
}

fn (mut driver SqliteDriver) exec_one(query string) !DriverRow {
	row := driver.conn.exec_one(query) or {
		if err.code() == sqlite.sqlite_done {
			return ErrNoRows{}
		}
		return err
	}
	return sqlite_row_to_row(row)
}

fn (mut driver SqliteDriver) exec_param_many(query string, params []string) ![]DriverRow {
	return sqlite_rows_to_rows(driver.conn.exec_param_many(query, params)!)
}

fn (mut driver SqliteDriver) exec_nullable(query string, params []string) ![]NullableRow {
	rows := if params.len == 0 {
		driver.conn.exec(query)!
	} else {
		driver.conn.exec_param_many(query, params)!
	}
	mut result := []NullableRow{cap: rows.len}
	for row in rows {
		result << nullable_from_flags(sqlite_row_to_row(row), row)
	}
	return result
}

fn nullable_from_flags[T](row DriverRow, source T) NullableRow {
	mut nulls := []bool{}
	for i in 0 .. row.vals.len {
		if source.is_null(i) {
			if nulls.len == 0 { nulls = []bool{len: row.vals.len} }
			nulls[i] = true
		}
	}
	return NullableRow{ DriverRow: row, nulls: nulls }
}

fn nullable_from_options(row DriverRow, vals []?string) NullableRow {
	mut nulls := []bool{}
	for i, value in vals {
		if value == none {
			if nulls.len == 0 { nulls = []bool{len: vals.len} }
			nulls[i] = true
		}
	}
	return NullableRow{ DriverRow: row, nulls: nulls }
}

fn (mut driver SqliteDriver) validate() !bool {
	return driver.conn.validate()!
}

fn (mut driver SqliteDriver) reset() ! {
	driver.conn.reset()!
}

fn (mut driver SqliteDriver) interrupt() {
	driver.conn.interrupt()
}

fn (mut driver SqliteDriver) transaction(command TransactionCommand, name string) ! {
	query := transaction_query(command, '"${name}"')
	code := driver.conn.exec_none(query)
	if code != sqlite.sqlite_done {
		return driver.conn.error_message(code, query)
	}
}

fn (mut driver SqliteDriver) close() ! {
	driver.conn.close()!
}

@[heap]
struct SqlitePreparedStmt {
mut:
	stmt   sqlite.Stmt
	closed bool
}

fn (mut prepared SqlitePreparedStmt) exec(params []string) ![]DriverRow {
	if prepared.closed {
		return error('db: prepared statement is closed')
	}
	return sqlite_rows_to_rows(prepared.stmt.exec_param_many(params)!)
}

fn (mut prepared SqlitePreparedStmt) exec_one(params []string) !DriverRow {
	rows := prepared.exec(params)!
	if rows.len == 0 {
		return ErrNoRows{}
	}
	return rows[0]
}

fn (mut prepared SqlitePreparedStmt) close() ! {
	if prepared.closed {
		return
	}
	prepared.closed = true
	prepared.stmt.close()
}

fn (mut driver SqliteDriver) prepare(query string) !PreparedStmt {
	stmt := driver.conn.prepare_stmt(query)!
	return &SqlitePreparedStmt{
		stmt: stmt
	}
}

$if db_mysql ? {
	@[heap]
	struct MysqlDriver {
	mut:
		conn  mysql.DB
		stmts &MysqlStmtCache = &MysqlStmtCache{}
	}

	fn open_mysql(config DriverConfig) !&Driver {
		mut mysql_config := mysql.Config{
			host:       if config.host != '' { config.host } else { '127.0.0.1' }
			port:       if config.port > 0 { u32(config.port) } else { u32(3306) }
			user:       config.user
			username:   config.username
			password:   config.password
			dbname:     config.dbname
			ssl_mode:   mysql_ssl_mode(config.ssl_mode)!
			ssl_key:    config.ssl_key
			ssl_cert:   config.ssl_cert
			ssl_ca:     config.ssl_ca
			ssl_capath: config.ssl_capath
			ssl_cipher: config.ssl_cipher
		}
		if mysql_uses_ssl_files(config) {
			mysql_config.flag = .client_ssl
		}
		conn := mysql.connect(mysql_config)!
		mut driver := &MysqlDriver{
			conn: conn
		}
		return driver
	}

	fn mysql_uses_ssl_files(config DriverConfig) bool {
		return config.ssl_key != '' || config.ssl_cert != '' || config.ssl_ca != ''
			|| config.ssl_capath != '' || config.ssl_cipher != ''
	}

	fn mysql_ssl_mode(value string) !mysql.SslMode {
		normalized := value.to_lower().replace('-', '_')
		return match normalized {
			'', 'unset' { mysql.SslMode.unset }
			'disabled', 'disable' { mysql.SslMode.disabled }
			'preferred', 'prefer' { mysql.SslMode.preferred }
			'required', 'require' { mysql.SslMode.required }
			'verify_ca' { mysql.SslMode.verify_ca }
			'verify_identity', 'verify_full' { mysql.SslMode.verify_identity }
			else { error('db: unsupported mysql ssl_mode `${value}`') }
		}
	}

	fn mysql_row_to_row(row mysql.Row, names []string) DriverRow {
		return DriverRow{
			vals:  row.vals.clone()
			names: names.clone()
		}
	}

	fn mysql_rows_to_rows(rows []mysql.Row, names []string) []DriverRow {
		mut normalized := []DriverRow{cap: rows.len}
		for row in rows {
			normalized << mysql_row_to_row(row, names)
		}
		return normalized
	}

	fn mysql_result_to_rows(result mysql.Result) []DriverRow {
		if result.result == nil {
			return []DriverRow{}
		}
		return mysql_rows_to_rows(result.rows(), result.field_names())
	}

	fn mysql_row_set_to_rows(result mysql.RowSet) []DriverRow {
		return mysql_rows_to_rows(result.rows, result.names)
	}

	fn (mut driver MysqlDriver) exec(query string) ![]DriverRow {
		result := driver.conn.query(query)!
		if result.result == nil {
			return []DriverRow{}
		}
		defer {
			unsafe { result.free() }
		}
		return mysql_result_to_rows(result)
	}

	fn (mut driver MysqlDriver) exec_one(query string) !DriverRow {
		rows := driver.exec(query)!
		if rows.len == 0 {
			return ErrNoRows{}
		}
		return rows[0]
	}

	fn (mut driver MysqlDriver) exec_param_many(query string, params []string) ![]DriverRow {
		return mysql_row_set_to_rows(driver.conn.exec_param_many_result(query, params)!)
	}

	fn (mut driver MysqlDriver) exec_nullable(query string, params []string) ![]NullableRow {
		if params.len == 0 {
			mut stream := driver.conn.query_stream(query)!
			defer { stream.close() }
			return mysql_nullable_rows(mut stream)
		}
		mut stmt := driver.conn.prepare_stream(query)!
		defer { stmt.close() }
		stmt.execute(params)!
		return mysql_nullable_rows(mut stmt)
	}

	fn mysql_nullable_rows[T](mut stream T) ![]NullableRow {
		names := stream.fields().map(it.name)
		mut rows := []NullableRow{}
		for {
			batch := stream.next_batch(256)!
			if batch.len == 0 { break }
			for row in batch {
				rows << nullable_from_options(DriverRow{row.values(), names.clone()}, row.vals)
			}
		}
		return rows
	}

	fn (mut driver MysqlDriver) validate() !bool {
		return driver.conn.validate()!
	}

	// mysql_reset_connection releases all server statements. Keep logical
	// statements usable across checkouts by preparing them again on demand.
	// Only native handles live here, so closing a logical statement after
	// reset never touches an invalid handle.
	@[heap]
	struct MysqlStmtCache {
	mut:
		next_id u64
		handles map[u64]mysql.StmtHandle
	}

	fn (mut cache MysqlStmtCache) release() {
		for _, stmt in cache.handles {
			stmt.close()
		}
		cache.handles.clear()
	}

	fn (mut driver MysqlDriver) reset() ! {
		driver.stmts.release()
		driver.conn.reset()!
	}

	fn (mut driver MysqlDriver) transaction(command TransactionCommand, name string) ! {
		driver.exec(transaction_query(command, '`${name}`'))!
	}

	fn (mut driver MysqlDriver) close() ! {
		driver.stmts.release()
		driver.conn.close()!
	}

	@[heap]
	struct MysqlPreparedStmt {
		conn  mysql.DB
		query string
		id    u64
	mut:
		cache  &MysqlStmtCache
		closed bool
	}

	fn (mut prepared MysqlPreparedStmt) exec(params []string) ![]DriverRow {
		if prepared.closed {
			return error('db: prepared statement is closed')
		}
		stmt := prepared.cache.handles[prepared.id] or {
			handle := prepared.conn.prepare(prepared.query)!
			prepared.cache.handles[prepared.id] = handle
			handle
		}
		return mysql_row_set_to_rows(stmt.execute_result(params)!)
	}

	fn (mut prepared MysqlPreparedStmt) exec_one(params []string) !DriverRow {
		rows := prepared.exec(params)!
		if rows.len == 0 {
			return ErrNoRows{}
		}
		return rows[0]
	}

	fn (mut prepared MysqlPreparedStmt) close() ! {
		if prepared.closed {
			return
		}
		prepared.closed = true
		if stmt := prepared.cache.handles[prepared.id] {
			prepared.cache.handles.delete(prepared.id)
			stmt.close()
		}
	}

	fn (mut driver MysqlDriver) prepare(query string) !PreparedStmt {
		handle := driver.conn.prepare(query)!
		driver.stmts.next_id++
		id := driver.stmts.next_id
		driver.stmts.handles[id] = handle
		return &MysqlPreparedStmt{
			conn:  driver.conn
			query: query
			id:    id
			cache: driver.stmts
		}
	}
}

$if db_pg ? {
	@[heap]
	struct PgDriver {
	mut:
		conn         &pg.Conn    = unsafe { nil }
		stmt_mu      &sync.Mutex = sync.new_mutex()
		next_stmt_id int
	}

	fn pg_config_from_driver_config(config DriverConfig) !pg.Config {
		return pg.Config{
			host:     config.host
			port:     config.port
			user:     config.user
			username: config.username
			password: config.password
			dbname:   config.dbname
			ssl_mode: pg_ssl_mode(config.ssl_mode)!
			ssl_key:  config.ssl_key
			ssl_cert: config.ssl_cert
			ssl_ca:   config.ssl_ca
			ssl_crl:  config.ssl_crl
		}
	}

	fn open_pg(config DriverConfig) !&Driver {
		conn := pg.connect_direct(pg_config_from_driver_config(config)!)!
		mut driver := &PgDriver{
			conn: conn
		}
		return driver
	}

	fn pg_ssl_mode(value string) !pg.SslMode {
		normalized := value.to_lower().replace('-', '_')
		return match normalized {
			'', 'unset' { pg.SslMode.unset }
			'disable', 'disabled' { pg.SslMode.disable }
			'allow' { pg.SslMode.allow }
			'prefer', 'preferred' { pg.SslMode.prefer }
			'require', 'required' { pg.SslMode.require }
			'verify_ca' { pg.SslMode.verify_ca }
			'verify_full' { pg.SslMode.verify_full }
			else { error('db: unsupported pg ssl_mode `${value}`') }
		}
	}

	fn pg_row_to_row(row pg.Row, names []string) DriverRow {
		return DriverRow{
			vals:  row.values()
			names: names.clone()
		}
	}

	fn pg_result_to_rows(result pg.Result) []DriverRow {
		mut normalized := []DriverRow{cap: result.rows.len}
		for row in result.rows {
			normalized << pg_row_to_row(row, result.names)
		}
		return normalized
	}

	fn (mut driver PgDriver) exec(query string) ![]DriverRow {
		return pg_result_to_rows(driver.conn.exec_result(query)!)
	}

	fn (mut driver PgDriver) exec_one(query string) !DriverRow {
		rows := driver.exec(query)!
		if rows.len == 0 {
			return ErrNoRows{}
		}
		return rows[0]
	}

	fn (mut driver PgDriver) exec_param_many(query string, params []string) ![]DriverRow {
		return pg_result_to_rows(driver.conn.exec_param_many_result(query, params)!)
	}

	fn (mut driver PgDriver) exec_nullable(query string, params []string) ![]NullableRow {
		result := if params.len == 0 {
			driver.conn.exec_result(query)!
		} else {
			driver.conn.exec_param_many_result(query, params)!
		}
		return result.rows.map(nullable_from_options(pg_row_to_row(it, result.names), it.vals))
	}

	fn (mut driver PgDriver) validate() !bool {
		return driver.conn.validate()!
	}

	fn (mut driver PgDriver) reset() ! {
		driver.conn.reset()!
	}

	fn (mut driver PgDriver) interrupt() {
		driver.conn.interrupt()
	}

	fn (mut driver PgDriver) close() ! {
		driver.conn.close()!
	}

	@[heap]
	struct PgPreparedStmt {
	mut:
		conn   &pg.Conn = unsafe { nil }
		name   string
		closed bool
	}

	fn (mut prepared PgPreparedStmt) exec(params []string) ![]DriverRow {
		if prepared.closed {
			return error('db: prepared statement is closed')
		}
		return pg_result_to_rows(prepared.conn.exec_prepared_result(prepared.name, params)!)
	}

	fn (mut prepared PgPreparedStmt) exec_one(params []string) !DriverRow {
		rows := prepared.exec(params)!
		if rows.len == 0 {
			return ErrNoRows{}
		}
		return rows[0]
	}

	fn (mut prepared PgPreparedStmt) close() ! {
		if prepared.closed {
			return
		}
		prepared.closed = true
		prepared.conn.deallocate(prepared.name)!
	}

	fn (mut driver PgDriver) prepare(query string) !PreparedStmt {
		// Statement names are session-scoped, so they only have to be unique
		// for this physical connection, and this driver owns exactly one.
		driver.stmt_mu.lock()
		driver.next_stmt_id++
		stmt_id := driver.next_stmt_id
		driver.stmt_mu.unlock()
		name := 'v_db_stmt_${stmt_id}'
		// With zero type OIDs PostgreSQL infers the parameters itself.
		// PQexecPrepared checks their count when binding values.
		driver.conn.prepare(name, query, 0)!
		return &PgPreparedStmt{
			conn: driver.conn
			name: name
		}
	}
}

$if db_mssql ? {
	@[heap]
	struct MssqlDriver {
	mut:
		conn mssql.Connection
	}

	fn open_mssql(config DriverConfig) !&Driver {
		conn := mssql.connect(mssql.Config{
			conn_str: config.conn_str
			dsn:      config.dsn
			driver:   config.driver
			server:   if config.server != '' { config.server } else { config.host }
			port:     config.port
			uid:      config.uid
			user:     config.user
			pwd:      config.pwd
			password: config.password
			dbname:   config.dbname
			options:  config.options
		})!
		mut driver := &MssqlDriver{
			conn: conn
		}
		return driver
	}

	fn mssql_row_to_row(row mssql.Row, names []string) DriverRow {
		return DriverRow{
			vals:  row.vals.clone()
			names: names.clone()
		}
	}

	fn mssql_rows_to_rows(rows []mssql.Row, names []string) []DriverRow {
		mut normalized := []DriverRow{cap: rows.len}
		for row in rows {
			normalized << mssql_row_to_row(row, names)
		}
		return normalized
	}

	fn mssql_result_to_rows(result mssql.Result) []DriverRow {
		return mssql_rows_to_rows(result.rows, result.names)
	}

	fn (mut driver MssqlDriver) exec(query string) ![]DriverRow {
		res := driver.conn.query(query)!
		return mssql_result_to_rows(res)
	}

	fn (mut driver MssqlDriver) exec_one(query string) !DriverRow {
		rows := driver.exec(query)!
		if rows.len == 0 {
			return ErrNoRows{}
		}
		return rows[0]
	}

	fn (mut driver MssqlDriver) exec_param_many(_ string, _ []string) ![]DriverRow {
		return error('db: mssql driver does not support exec_param_many')
	}

	fn (mut driver MssqlDriver) exec_nullable(query string, params []string) ![]NullableRow {
		if params.len > 0 { return error('db: mssql driver does not support exec_param_many') }
		result := driver.conn.query(query)!
		return result.rows.map(nullable_from_flags(mssql_row_to_row(it, result.names), it))
	}

	fn (mut driver MssqlDriver) validate() !bool {
		driver.conn.query('SELECT 1')!
		return true
	}

	fn (mut driver MssqlDriver) reset() ! {
	}

	fn (mut driver MssqlDriver) transaction(command TransactionCommand, name string) ! {
		if name.len > 32 {
			return error('db: mssql savepoint names must not exceed 32 characters')
		}
		query := match command {
			.begin { 'BEGIN TRANSACTION' }
			.commit { 'COMMIT TRANSACTION' }
			.rollback { 'ROLLBACK TRANSACTION' }
			.savepoint { 'SAVE TRANSACTION [${name}]' }
			.rollback_to { 'ROLLBACK TRANSACTION [${name}]' }
			.release_savepoint {
				return error('db: mssql does not support releasing savepoints')
			}
		}
		driver.exec(query)!
	}

	fn (mut driver MssqlDriver) close() ! {
		driver.conn.close()
	}

	@[heap]
	struct MssqlPreparedStmt {
	mut:
		stmt   mssql.PreparedStmt
		closed bool
	}

	fn (mut prepared MssqlPreparedStmt) exec(params []string) ![]DriverRow {
		if prepared.closed {
			return error('db: prepared statement is closed')
		}
		mut nullable := []?string{cap: params.len}
		for param in params {
			nullable << param
		}
		return mssql_result_to_rows(prepared.stmt.exec(nullable)!)
	}

	fn (mut prepared MssqlPreparedStmt) exec_one(params []string) !DriverRow {
		rows := prepared.exec(params)!
		if rows.len == 0 {
			return ErrNoRows{}
		}
		return rows[0]
	}

	fn (mut prepared MssqlPreparedStmt) close() ! {
		if prepared.closed {
			return
		}
		prepared.closed = true
		prepared.stmt.close()
	}

	fn (mut driver MssqlDriver) prepare(query string) !PreparedStmt {
		stmt := driver.conn.prepare(query)!
		return &MssqlPreparedStmt{
			stmt: stmt
		}
	}
}
