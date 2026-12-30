module pg

import io
import os
import orm
import time

$if $pkgconfig('libpq') {
	#pkgconfig --cflags --libs libpq
} $else {
	$if msvc {
		#flag -llibpq
	} $else $if windows {
		// GCC and TCC need a GNU-compatible import library, not MSVC's libpq.lib.
		// Keep the path explicit so a missing dependency names the expected file.
		#flag @VEXEROOT/thirdparty/pg/win64/mingw/libpq.dll.a
	} $else {
		#flag -lpq
	}
	#flag linux -I/usr/include/postgresql
	//#flag linux -Ipostgresql // cross compiling to linux

	#flag darwin -I/opt/local/include/postgresql11
	#flag darwin -L/opt/local/lib/postgresql11

	#flag darwin -I/usr/local/opt/libpq/include
	#flag darwin -L/usr/local/opt/libpq/lib

	#flag darwin -I/opt/homebrew/include
	#flag darwin -L/opt/homebrew/lib

	#flag darwin -I/opt/homebrew/opt/libpq/include
	#flag darwin -L/opt/homebrew/opt/libpq/lib

	#flag windows -I @VEXEROOT/thirdparty/pg/libpq
	#flag windows -L @VEXEROOT/thirdparty/pg/win64

	#flag freebsd -I/usr/local/include
	#flag freebsd -L/usr/local/lib

	#flag openbsd -I/usr/local/include/postgresql
	#flag openbsd -L/usr/local/lib
}

$if cross_compile ?&& linux {
	#include <libpq/libpq-fe.h>
	#include <libpq/pg_config.h>

	//#flag -lpq // libpq.a is located in LINUXROOT/lib/x86_64-linux-gnu/libpq.a
	// The bundled linuxroot ships libpq.a but no libpgcommon.a / libpgport.a,
	// so libpq's references to pg_snprintf, strlcpy, pg_freeaddrinfo_all etc.
	// are unresolved at link time. Provide minimal stubs that delegate to libc.
	#flag @VEXEROOT/thirdparty/pg/pgport_stubs.c
} $else {
	// PostgreSQL Source Code
	// https://doxygen.postgresql.org/libpq-fe_8h.html
	#include <libpq-fe.h>

	// for PG_VERSION_NUM, which is defined everywhere at least since PG 9.5
	#include <pg_config.h>
}

// for orm
$if windows {
	#include <winsock2.h>
} $else {
	#include <arpa/inet.h>
}

#include "@VMODROOT/vlib/db/pg/compatibility.h"

// Conn is a single libpq connection. It is NOT safe for concurrent use by
// multiple V threads (libpq enforces serial use of `PGconn*`). Use it pinned
// for operations that require a specific connection (LISTEN/NOTIFY, prepared
// statements scoped to the session, manual transactions). For pooled,
// thread-safe access prefer `DB`, which checks out a Conn per call.
@[heap]
pub struct Conn {
mut:
	conn       voidptr = nil
	pool       &Pool   = nil
	created_at time.Time
	bad        bool
}

pub struct Row {
pub mut:
	vals []?string
}

// val returns the value at `index`, flattening SQL NULL to an empty string.
pub fn (row Row) val(index int) string {
	if val := row.vals[index] {
		return val
	}
	return ''
}

// values returns all row values, flattening SQL NULL to empty strings.
pub fn (row Row) values() []string {
	mut values := []string{cap: row.vals.len}
	for val in row.vals {
		values << if value := val { value } else { '' }
	}
	return values
}

// val_opt returns the raw optional value at `index`.
pub fn (row Row) val_opt(index int) ?string {
	return row.vals[index]
}

pub struct RowNoNull {
pub mut:
	vals []string
}

// Field contains the metadata that libpq reports for a result column.
pub struct Field {
pub:
	name          string
	type_oid      u32
	type_modifier int
	size          int
	format        int
	table_oid     u32
	table_column  int
}

pub struct Result {
pub:
	cols   map[string]int
	names  []string
	rows   []Row
	fields []Field
}

// SslMode controls PostgreSQL SSL/TLS negotiation through libpq's `sslmode`
// connection keyword.
pub enum SslMode {
	unset
	disable
	allow
	prefer
	require
	verify_ca
	verify_full
}

// Notification represents a notification received from the server via LISTEN/NOTIFY
pub struct Notification {
pub:
	channel string // notification channel name
	pid     int    // process ID of notifying server process
	payload string // notification payload string (may be empty)
}

pub struct Config {
pub:
	host     string = 'localhost'
	port     int    = 5432
	user     string
	username string
	password string
	dbname   string
	// SSL/TLS configuration, passed through to libpq connection keywords.
	ssl_mode SslMode
	ssl_key  string // client key file path, maps to sslkey
	ssl_cert string // client certificate file path, maps to sslcert
	ssl_ca   string // CA certificate file path, maps to sslrootcert
	ssl_crl  string // certificate revocation list file path, maps to sslcrl
}

//

pub struct C.pg_result {}

pub struct C.pg_conn {}

@[typedef]
pub struct C.PGresult {}

@[typedef]
pub struct C.PGconn {}

@[typedef]
pub struct C.PGcancel {}

// PGnotify represents a notification received from the server via LISTEN/NOTIFY
@[typedef]
pub struct C.PGnotify {
	relname &char // notification channel name
	be_pid  int   // process ID of notifying server process
	extra   &char // notification payload string
}

pub enum ConnStatusType {
	ok  = C.CONNECTION_OK
	bad = C.CONNECTION_BAD
	// Non-blocking mode only below here
	// The existence of these should never be relied upon - they should only be used for user feedback or similar purposes.
	started           = C.CONNECTION_STARTED // Waiting for connection to be made.
	made              = C.CONNECTION_MADE // Connection OK; waiting to send.
	awaiting_response = C.CONNECTION_AWAITING_RESPONSE // Waiting for a response from the postmaster.
	auth_ok           = C.CONNECTION_AUTH_OK // Received authentication; waiting for backend startup.
	setenv            = C.CONNECTION_SETENV // Negotiating environment.
	ssl_startup       = C.CONNECTION_SSL_STARTUP // Negotiating SSL.
	needed            = C.CONNECTION_NEEDED // Internal state: connect() needed . Available in PG 8
	check_writable    = C.CONNECTION_CHECK_WRITABLE // Check if we could make a writable connection. Available since PG 10
	consume           = C.CONNECTION_CONSUME // Wait for any pending message and consume them. Available since PG 10
	gss_startup       = C.CONNECTION_GSS_STARTUP // Negotiating GSSAPI; available since PG 12
}

@[typedef]
pub enum ExecStatusType {
	empty_query    = C.PGRES_EMPTY_QUERY // empty query string was executed
	command_ok     = C.PGRES_COMMAND_OK // a query command that doesn't return anything was executed properly by the backend
	tuples_ok      = C.PGRES_TUPLES_OK // a query command that returns tuples was executed properly by the backend, PGresult contains the result tuples
	copy_out       = C.PGRES_COPY_OUT // Copy Out data transfer in progress
	copy_in        = C.PGRES_COPY_IN // Copy In data transfer in progress
	bad_response   = C.PGRES_BAD_RESPONSE // an unexpected response was recv'd from the backend
	nonfatal_error = C.PGRES_NONFATAL_ERROR // notice or warning message
	fatal_error    = C.PGRES_FATAL_ERROR // query failed
	copy_both      = C.PGRES_COPY_BOTH // Copy In/Out data transfer in progress
	single_tuple   = C.PGRES_SINGLE_TUPLE // single tuple from larger resultset
}

//

fn C.PQconnectdb(const_conninfo &char) &C.PGconn

fn C.PQstatus(const_conn &C.PGconn) i32

fn C.PQtransactionStatus(const_conn &C.PGconn) i32

fn C.PQerrorMessage(const_conn &C.PGconn) &char

fn C.PQexec(res &C.PGconn, const_query &char) &C.PGresult

fn C.PQgetCancel(conn &C.PGconn) &C.PGcancel

fn C.PQcancel(cancel &C.PGcancel, errbuf &char, errbufsize i32) i32

fn C.PQfreeCancel(cancel &C.PGcancel)

//

fn C.PQgetisnull(const_res &C.PGresult, i32, i32) i32

fn C.PQgetvalue(const_res &C.PGresult, i32, i32) &char

fn C.PQresultStatus(const_res &C.PGresult) i32

fn C.PQcmdStatus(res &C.PGresult) &char

fn C.PQresultErrorField(const_res &C.PGresult, fieldcode i32) &char

fn C.PQntuples(const_res &C.PGresult) i32

fn C.PQnfields(const_res &C.PGresult) i32

fn C.PQfname(const_res &C.PGresult, i32) &char

fn C.PQftype(const_res &C.PGresult, i32) u32

fn C.PQfmod(const_res &C.PGresult, i32) i32

fn C.PQfsize(const_res &C.PGresult, i32) i32

fn C.PQfformat(const_res &C.PGresult, i32) i32

fn C.PQftable(const_res &C.PGresult, i32) u32

fn C.PQftablecol(const_res &C.PGresult, i32) i32

// Params:
// const Oid *paramTypes
// const char *const *paramValues
// const int *paramLengths
// const int *paramFormats
fn C.PQexecParams(conn &C.PGconn, const_command &char, nParams i32, const_paramTypes &u32, const_paramValues voidptr,
	const_paramLengths &i32, const_paramFormats &i32, resultFormat i32) &C.PGresult

fn C.PQputCopyData(conn &C.PGconn, const_buffer &char, nbytes i32) i32

fn C.PQputCopyEnd(conn &C.PGconn, const_errmsg &char) i32

fn C.PQgetCopyData(conn &C.PGconn, buffer &&char, async i32) i32

fn C.PQgetResult(conn &C.PGconn) &C.PGresult

fn C.PQresultErrorMessage(res &C.PGresult) &char

fn C.PQprepare(conn &C.PGconn, const_stmtName &char, const_query &char, nParams i32, const_param_types &&char) &C.PGresult

fn C.PQexecPrepared(conn &C.PGconn, const_stmtName &char, nParams i32, const_paramValues voidptr,
	const_paramLengths &i32, const_paramFormats &i32, resultFormat i32) &C.PGresult

// cleanup

fn C.PQclear(res &C.PGresult)

fn C.PQfreemem(ptr voidptr)

fn C.PQfinish(conn &C.PGconn)

// LISTEN/NOTIFY support
fn C.PQnotifies(conn &C.PGconn) &C.PGnotify

fn C.PQconsumeInput(conn &C.PGconn) i32

fn C.PQsocket(conn &C.PGconn) i32

fn C.PQescapeLiteral(conn &C.PGconn, str &char, length uint) &char

fn conninfo_needs_quotes(value string) bool {
	for ch in value {
		if ch.is_space() || ch == `'` || ch == `\\` {
			return true
		}
	}
	return false
}

fn escape_conninfo_value(value string) string {
	if !conninfo_needs_quotes(value) {
		return value
	}
	mut escaped := []u8{cap: value.len + 2}
	escaped << `'`
	for ch in value {
		if ch == `\\` || ch == `'` {
			escaped << `\\`
		}
		escaped << ch
	}
	escaped << `'`
	return escaped.bytestr()
}

fn (mode SslMode) conninfo_value() string {
	return match mode {
		.unset { '' }
		.disable { 'disable' }
		.allow { 'allow' }
		.prefer { 'prefer' }
		.require { 'require' }
		.verify_ca { 'verify-ca' }
		.verify_full { 'verify-full' }
	}
}

// connection_user returns the configured username, accepting both `user` and `username`.
pub fn (config Config) connection_user() !string {
	if config.user != '' && config.username != '' && config.user != config.username {
		return error('db.pg: Config.user and Config.username must match when both are set')
	}
	if config.user != '' {
		return config.user
	}
	return config.username
}

fn (config Config) conninfo() !string {
	mut parts := []string{cap: 10}
	if config.host != '' {
		parts << 'host=${escape_conninfo_value(config.host)}'
	}
	if config.port > 0 {
		parts << 'port=${config.port}'
	}
	user := config.connection_user()!
	if user != '' {
		parts << 'user=${escape_conninfo_value(user)}'
	}
	if config.dbname != '' {
		parts << 'dbname=${escape_conninfo_value(config.dbname)}'
	}
	if config.password != '' {
		parts << 'password=${escape_conninfo_value(config.password)}'
	}
	if config.ssl_mode != .unset {
		parts << 'sslmode=${config.ssl_mode.conninfo_value()}'
	}
	if config.ssl_cert != '' {
		parts << 'sslcert=${escape_conninfo_value(config.ssl_cert)}'
	}
	if config.ssl_key != '' {
		parts << 'sslkey=${escape_conninfo_value(config.ssl_key)}'
	}
	if config.ssl_ca != '' {
		parts << 'sslrootcert=${escape_conninfo_value(config.ssl_ca)}'
	}
	if config.ssl_crl != '' {
		parts << 'sslcrl=${escape_conninfo_value(config.ssl_crl)}'
	}
	return parts.join(' ')
}

// connect_slot opens a single libpq connection and returns it as an
// `IdleSlot` (raw handle + creation timestamp). The pool wraps the slot in a
// fresh `&Conn` per checkout so the wrapper cannot be revived by a stale
// reference after release.
fn connect_slot(conninfo string) !IdleSlot {
	conn := C.PQconnectdb(&char(conninfo.str))
	if conn == 0 {
		return error('libpq memory allocation error')
	}
	status := unsafe { ConnStatusType(C.PQstatus(conn)) }
	if status != .ok {
		c_error_msg := unsafe { cstring_to_vstring(C.PQerrorMessage(conn)) }
		C.PQfinish(conn)
		return error('Connection to a PG database failed: ${c_error_msg}')
	}
	return IdleSlot{
		handle:     conn
		created_at: time.now()
	}
}

// physical_close_handle tears down a raw libpq handle. Used by the pool when
// it discards an expired/broken slot or unwinds during shutdown.
fn physical_close_handle(handle voidptr) {
	if handle != nil {
		C.PQfinish(handle)
	}
}

// slot_expired reports whether `slot` has lived longer than `max_lifetime`.
// A `max_lifetime` of zero means "no limit".
fn slot_expired(slot IdleSlot, max_lifetime time.Duration) bool {
	if max_lifetime <= 0 {
		return false
	}
	return time.now() - slot.created_at > max_lifetime
}

// slot_bad reports whether the libpq handle in `slot` is unsafe to reuse.
fn slot_bad(slot IdleSlot) bool {
	if slot.bad {
		return true
	}
	if slot.handle == nil {
		return true
	}
	status := unsafe { ConnStatusType(C.PQstatus(slot.handle)) }
	// Closing a non-idle session rolls back any unfinished transaction before
	// another borrower can inherit it, without running SQL under the pool lock.
	return status == .bad || C.PQtransactionStatus(slot.handle) != C.PQTRANS_IDLE
}

// ensure_active errors if this wrapper has been detached from its handle.
// The pool nils `c.conn` during release() so any stale `&Conn` kept by user
// code becomes inert here — it can never reach the underlying PGconn*, even
// if the pool has since handed that same physical handle to another caller.
fn (mut c Conn) ensure_active() ! {
	if isnil(c.conn) {
		return error('pg: operation on released Conn (was close() called?)')
	}
}

// is_bad reports whether the underlying libpq connection has gone bad
// (e.g. dropped TCP, server idle-timeout).
pub fn (mut c Conn) is_bad() bool {
	if c.bad {
		return true
	}
	if c.conn == nil {
		return true
	}
	status := unsafe { ConnStatusType(C.PQstatus(c.conn)) }
	return status == .bad
}

// is_expired reports whether the conn has lived longer than `max_lifetime`.
// A `max_lifetime` of zero means "no limit".
pub fn (mut c Conn) is_expired(max_lifetime time.Duration) bool {
	if max_lifetime <= 0 {
		return false
	}
	return time.now() - c.created_at > max_lifetime
}

// physical_close unconditionally tears down the libpq connection.
// It is unsafe because the caller must not use the conn afterwards.
@[unsafe]
fn (mut c Conn) physical_close() {
	if c.conn != nil {
		C.PQfinish(c.conn)
		c.conn = nil
	}
}

fn res_to_rows(res voidptr) []Row {
	nr_rows := C.PQntuples(res)
	nr_cols := C.PQnfields(res)

	mut rows := []Row{}
	for i in 0 .. nr_rows {
		mut row := Row{}
		for j in 0 .. nr_cols {
			if C.PQgetisnull(res, i, j) != 0 {
				row.vals << none
			} else {
				val := C.PQgetvalue(res, i, j)
				row.vals << unsafe { cstring_to_vstring(val) }
			}
		}
		rows << row
	}

	C.PQclear(res)
	return rows
}

fn res_to_rows_no_null(res voidptr) []RowNoNull {
	nr_rows := C.PQntuples(res)
	nr_cols := C.PQnfields(res)
	mut rows := []RowNoNull{}
	for i in 0 .. nr_rows {
		mut row := RowNoNull{}
		for j in 0 .. nr_cols {
			val := C.PQgetvalue(res, i, j)
			row.vals << unsafe { cstring_to_vstring(val) }
		}
		rows << row
	}
	C.PQclear(res)
	return rows
}

// res_to_result creates a `Result` struct out of a `C.PGresult` pointer
fn res_to_result(res voidptr) Result {
	nr_rows := C.PQntuples(res)
	nr_cols := C.PQnfields(res)

	mut cols := map[string]int{}
	mut names := []string{}
	mut fields := []Field{cap: nr_cols}
	for j in 0 .. nr_cols {
		field_name := unsafe { cstring_to_vstring(C.PQfname(res, j)) }
		cols[field_name] = j
		names << field_name
		fields << Field{
			name:          field_name
			type_oid:      C.PQftype(res, j)
			type_modifier: C.PQfmod(res, j)
			size:          C.PQfsize(res, j)
			format:        C.PQfformat(res, j)
			table_oid:     C.PQftable(res, j)
			table_column:  C.PQftablecol(res, j)
		}
	}
	mut rows := []Row{}
	for i in 0 .. nr_rows {
		mut row := Row{}
		for j in 0 .. nr_cols {
			if C.PQgetisnull(res, i, j) != 0 {
				row.vals << none
			} else {
				val := C.PQgetvalue(res, i, j)
				row.vals << unsafe { cstring_to_vstring(val) }
			}
		}
		rows << row
	}

	C.PQclear(res)
	return Result{
		cols:   cols
		names:  names
		rows:   rows
		fields: fields
	}
}

// close releases this conn back to its pool. Safe to call more than once:
// `release` detaches the wrapper from the underlying handle on the first
// call (nils `c.conn`), so any subsequent close or method invocation on the
// same `&Conn` is a no-op or a benign error rather than a use-after-free.
pub fn (mut c Conn) close() ! {
	if isnil(c.pool) {
		unsafe { c.physical_close() }
		return
	}
	mut pool := c.pool
	pool.release(c)
}

// q_int submit a command to the database server and
// returns an the first field in the first tuple
// converted to an int. If no row is found or on
// command failure, an error is returned
pub fn (mut c Conn) q_int(query string) !int {
	rows := c.exec(query)!
	if rows.len == 0 {
		return error('q_int "${query}" not found')
	}
	row := rows[0]
	if row.vals.len == 0 {
		return 0
	}
	val := row.vals[0]
	return val or { '0' }.int()
}

// q_string submit a command to the database server and
// returns an the first field in the first tuple
// as a string. If no row is found or on
// command failure, an error is returned
pub fn (mut c Conn) q_string(query string) !string {
	rows := c.exec(query)!
	if rows.len == 0 {
		return error('q_string "${query}" not found')
	}
	row := rows[0]
	if row.vals.len == 0 {
		return ''
	}
	val := row.vals[0]
	return val or { '' }
}

// q_strings submit a command to the database server and
// returns the resulting row set. Alias of `exec`
pub fn (mut c Conn) q_strings(query string) ![]Row {
	return c.exec(query)
}

// exec submits a command to the database server and wait for the result, returning an error on failure and a row set on success
pub fn (mut c Conn) exec(query string) ![]Row {
	c.ensure_active()!
	res := C.PQexec(c.conn, &char(query.str))
	return c.handle_error_or_rows(res, 'exec')
}

// exec_no_null works like exec, but the fields can't be NULL, no optionals
pub fn (mut c Conn) exec_no_null(query string) ![]RowNoNull {
	c.ensure_active()!
	res := C.PQexec(c.conn, &char(query.str))
	return c.handle_error_or_rows_no_null(res, 'exec')
}

// exec_result submits a command to the database server and wait for the result, returning an error on failure and a `Result` set on success
pub fn (mut c Conn) exec_result(query string) !Result {
	c.ensure_active()!
	res := C.PQexec(c.conn, &char(query.str))
	return c.handle_error_or_result(res, 'exec_result')
}

fn rows_first_or_empty(rows []Row) !Row {
	if rows.len == 0 {
		return error('no row')
	}
	return rows[0]
}

// exec_one executes a query and returns its first row as a result, or an error on failure
pub fn (mut c Conn) exec_one(query string) !Row {
	c.ensure_active()!
	res := C.PQexec(c.conn, &char(query.str))
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		C.PQclear(res)
		return error('pg exec error: "${e}"')
	}
	row := rows_first_or_empty(res_to_rows(res))!
	return row
}

// exec_param_many executes a query with the parameters provided as ($1), ($2), ($n)
pub fn (mut c Conn) exec_param_many(query string, params []string) ![]Row {
	c.ensure_active()!
	unsafe {
		mut param_vals := []&char{len: params.len}
		for i in 0 .. params.len {
			param_vals[i] = &char(params[i].str)
		}

		res := C.PQexecParams(c.conn, &char(query.str), params.len, 0, param_vals.data, 0, 0, 0)
		return c.handle_error_or_rows(res, 'exec_param_many')
	}
}

// exec_param_many executes a query with the parameters provided as ($1), ($2), ($n) and returns a `Result`
pub fn (mut c Conn) exec_param_many_result(query string, params []string) !Result {
	c.ensure_active()!
	unsafe {
		mut param_vals := []&char{len: params.len}
		for i in 0 .. params.len {
			param_vals[i] = &char(params[i].str)
		}

		res := C.PQexecParams(c.conn, &char(query.str), params.len, 0, param_vals.data, 0, 0, 0)
		return c.handle_error_or_result(res, 'exec_param_many_result')
	}
}

// exec_param executes a query with 1 parameter ($1), and returns either an error on failure, or the full result set on success
pub fn (mut c Conn) exec_param(query string, param string) ![]Row {
	return c.exec_param_many(query, [param])
}

// exec_param2 executes a query with 2 parameters ($1) and ($2), and returns either an error on failure, or the full result set on success
pub fn (mut c Conn) exec_param2(query string, param string, param2 string) ![]Row {
	return c.exec_param_many(query, [param, param2])
}

// prepare creates a prepared statement. Pass zero to let PostgreSQL infer the parameters.
// Prepared statements are session-scoped: prepare, execute, and deallocate them on the same connection.
pub fn (mut c Conn) prepare(name string, query string, num_params int) ! {
	c.ensure_active()!
	res :=
		C.PQprepare(c.conn, &char(name.str), &char(query.str), num_params, 0) // defining param types is optional

	return c.handle_error(res, 'prepare')
}

// exec_prepared sends a request to execute a prepared statement with given parameters, and waits for the result. The number of parameters must match with the parameters declared in the prepared statement.
pub fn (mut c Conn) exec_prepared(name string, params []string) ![]Row {
	c.ensure_active()!
	unsafe {
		mut param_vals := []&char{len: params.len}
		for i in 0 .. params.len {
			param_vals[i] = &char(params[i].str)
		}

		res := C.PQexecPrepared(c.conn, &char(name.str), params.len, param_vals.data, 0, 0, 0)
		return c.handle_error_or_rows(res, 'exec_prepared')
	}
}

// exec_prepared sends a request to execute a prepared statement with given parameters, and waits for the result. The number of parameters must match with the parameters declared in the prepared statement.
// returns `Result`
pub fn (mut c Conn) exec_prepared_result(name string, params []string) !Result {
	c.ensure_active()!
	unsafe {
		mut param_vals := []&char{len: params.len}
		for i in 0 .. params.len {
			param_vals[i] = &char(params[i].str)
		}

		res := C.PQexecPrepared(c.conn, &char(name.str), params.len, param_vals.data, 0, 0, 0)
		return c.handle_error_or_result(res, 'exec_prepared_result')
	}
}

// deallocate releases a prepared statement created with prepare.
// Prepared statements are session-scoped, so this must run on the connection that created it.
pub fn (mut c Conn) deallocate(name string) ! {
	c.ensure_active()!
	quoted := '"' + name.replace('"', '""') + '"'
	query := 'DEALLOCATE ${quoted}'
	res := C.PQexec(c.conn, &char(query.str))
	return c.handle_error(res, 'deallocate')
}

fn (mut c Conn) mark_bad_if_disconnected() {
	status := unsafe { ConnStatusType(C.PQstatus(c.conn)) }
	if status == .bad {
		c.bad = true
	}
}

// PgError is the error db.pg returns when the server refuses a statement. Its
// `msg()` is the text db.pg has always returned; the fields carry what libpq
// reports apart (`PQresultErrorField`), so that a caller can branch on the
// SQLSTATE or the violated constraint without parsing the message:
// ```v ignore
// db.exec_param_many(query, params) or {
// 	if err is pg.PgError && err.sqlstate == '23505' {
// 		// unique_violation on err.constraint
// 	}
// }
// ```
// A field libpq does not report for the error is an empty string.
pub struct PgError {
	Error
pub:
	label      string // the db.pg operation that failed, e.g. `exec_param_many`
	text       string // libpq's whole error message, as `PQerrorMessage` gives it
	severity   string // `ERROR`, `FATAL` or `PANIC`, not localized
	sqlstate   string // the five-character SQLSTATE, e.g. `23505`
	primary    string // the primary message, one line
	detail     string // the detail message; it can contain row values
	hint       string // the hint
	schema     string // the schema of the table or constraint the error names
	table      string // the table the error names
	column     string // the column the error names
	data_type  string // the data type the error names
	constraint string // the constraint the error names
}

// msg returns the message db.pg has always returned for a failed statement.
pub fn (e PgError) msg() string {
	return 'pg ${e.label} error:\n${e.text}'
}

// error_field returns a copy of one field of the error in `res`, or '' when it has none.
fn error_field(res voidptr, code u8) string {
	if res == nil {
		return ''
	}
	field := C.PQresultErrorField(res, i32(code))
	if field == nil {
		return ''
	}
	return unsafe { cstring_to_vstring(field) }
}

// result_error builds the error of a failed statement, and clears `res`.
// It must be called before `res` is cleared: the fields live in it.
fn (mut c Conn) result_error(res voidptr, elabel string, e string) PgError {
	err := PgError{
		label:      elabel
		text:       e.clone()
		severity:   error_field(res, `V`)
		sqlstate:   error_field(res, `C`)
		primary:    error_field(res, `M`)
		detail:     error_field(res, `D`)
		hint:       error_field(res, `H`)
		schema:     error_field(res, `s`)
		table:      error_field(res, `t`)
		column:     error_field(res, `c`)
		data_type:  error_field(res, `d`)
		constraint: error_field(res, `n`)
	}
	C.PQclear(res)
	c.mark_bad_if_disconnected()
	$if trace_pg_error ? {
		eprintln('pg error: ${err.text}')
	}
	return err
}

fn (mut c Conn) handle_error_or_rows(res voidptr, elabel string) ![]Row {
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		return c.result_error(res, elabel, e)
	}
	return res_to_rows(res)
}

fn (mut c Conn) handle_error_or_rows_no_null(res voidptr, elabel string) ![]RowNoNull {
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		return c.result_error(res, elabel, e)
	}
	return res_to_rows_no_null(res)
}

// hande_error_or_result is an internal function similar to handle_error_or_rows that returns `Result` instead of `[]Row`
fn (mut c Conn) handle_error_or_result(res voidptr, elabel string) !Result {
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		return c.result_error(res, elabel, e)
	}
	return res_to_result(res)
}

fn (mut c Conn) handle_error(res voidptr, elabel string) ! {
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		return c.result_error(res, elabel, e)
	}
	// The success path still owns `res`, so it must be cleared here.
	C.PQclear(res)
}

// drain_results consumes and clears every result libpq still has queued for
// this connection. When a COPY ends, libpq keeps the final result pending;
// leaving it unread makes the next PQexec fail with
// "another command is already in progress".
fn (mut c Conn) drain_results() {
	for {
		res := C.PQgetResult(c.conn)
		if res == nil {
			break
		}
		C.PQclear(res)
	}
}

// discard_copy_out consumes and frees the remaining COPY OUT data, so the
// connection reaches the end of the COPY and its final result can be drained.
fn (mut c Conn) discard_copy_out() {
	for {
		address := &char(nil)
		n_bytes := C.PQgetCopyData(c.conn, &address, 0)
		if n_bytes <= 0 {
			// -1: end of COPY data; -2: read error. Both end the COPY stream.
			break
		}
		if address != 0 {
			C.PQfreemem(address)
		}
	}
}

// copy_read_chunk normalizes both reader EOF conventions to a zero-length read.
fn copy_read_chunk(mut file io.ReaderWriter, mut buf []u8) !int {
	return file.read(mut buf) or {
		if err is io.Eof || err is os.Eof {
			return 0
		}
		return err
	}
}

// copy_expert executes a COPY command. COPY FROM STDIN finishes normally at EOF.
// https://www.postgresql.org/docs/9.5/libpq-copy.html
pub fn (mut c Conn) copy_expert(query string, mut file io.ReaderWriter) !int {
	c.ensure_active()!
	mut res := C.PQexec(c.conn, &char(query.str))
	status := unsafe { ExecStatusType(C.PQresultStatus(res)) }
	defer {
		C.PQclear(res)
	}
	// COPY switches the connection to COPY_IN/COPY_OUT, so every exit path below
	// ends the COPY (if one is open) before this drain; otherwise PQgetResult would
	// wait for copy data forever.
	defer {
		c.drain_results()
	}

	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		return error('pg copy error:\n${e}')
	}

	if status == .copy_in {
		mut buf := []u8{len: 4 * 1024}
		for {
			n := copy_read_chunk(mut file, mut buf) or {
				msg := 'pg copy error: Failed to read from input'
				C.PQputCopyEnd(c.conn, &char(msg.str))
				return err
			}
			if n <= 0 {
				break
			}

			code := C.PQputCopyData(c.conn, buf.data, n)
			if code == -1 {
				msg := 'pg copy error: Failed to send data'
				C.PQputCopyEnd(c.conn, &char(msg.str))
				return error('${msg}, code=${code}')
			}
		}

		code := C.PQputCopyEnd(c.conn, &char(nil))

		if code != 1 {
			return error('pg copy error: Failed to finish copy command, code: ${code}')
		}
	} else if status == .copy_out {
		for {
			address := &char(nil)
			n_bytes := C.PQgetCopyData(c.conn, &address, 0)
			if n_bytes > 0 {
				mut local_buf := []u8{len: n_bytes}
				unsafe { C.memcpy(&u8(local_buf.data), address, n_bytes) }
				file.write(local_buf) or {
					C.PQfreemem(address)
					// The COPY must still run to completion before the drain
					// below, so discard the rest of the output.
					c.discard_copy_out()
					return err
				}
			} else if n_bytes == -1 {
				break
			} else if n_bytes == -2 {
				// consult PQerrorMessage for the reason
				return error('pg copy error: read error')
			}
			if address != 0 {
				C.PQfreemem(address)
			}
		}
	}

	// Ending the data stream does not imply that the server accepted the COPY.
	// The deferred drain still clears any results after this command.
	if status in [.copy_in, .copy_out] {
		final_result := C.PQgetResult(c.conn)
		if final_result == nil {
			c.mark_bad_if_disconnected()
			return error('pg copy error: missing final result')
		}
		if C.PQresultStatus(final_result) != C.PGRES_COMMAND_OK {
			// result_error copies the message before clearing final_result.
			message := unsafe { C.PQresultErrorMessage(final_result).vstring() }
			return c.result_error(final_result, 'copy', message)
		}
		C.PQclear(final_result)
	}

	return 0
}

fn pg_stmt_worker(mut c Conn, query string, data orm.QueryData, where orm.QueryData) ![]Row {
	mut param_types := []u32{}
	mut param_vals := []&char{}
	// C's PQexecParams reads these as `const int *` (4-byte C ints); back them with
	// i32 so `.data` matches the C ABI (a V `[]int` is now 64-bit per element).
	mut param_lens := []i32{}
	mut param_formats := []i32{}

	pg_stmt_binder(mut param_types, mut param_vals, mut param_lens, mut param_formats, data)
	pg_stmt_binder(mut param_types, mut param_vals, mut param_lens, mut param_formats, where)

	res := C.PQexecParams(c.conn, &char(query.str), param_vals.len, param_types.data,
		param_vals.data, param_lens.data, param_formats.data, 0) // here, the last 0 means require text results, 1 - binary results
	return c.handle_error_or_rows(res, 'orm_stmt_worker')
}

pub enum PQTransactionLevel {
	read_uncommitted
	read_committed
	repeatable_read
	serializable
}

@[params]
pub struct PQTransactionParam {
pub:
	transaction_level PQTransactionLevel = .repeatable_read
}

// begin_on_conn begins a transaction on this single connection. Most callers
// should use `DB.begin()` instead, which returns a `Tx` that owns the
// underlying conn for the lifetime of the transaction.
pub fn (mut c Conn) begin_on_conn(param PQTransactionParam) ! {
	c.ensure_active()!
	mut sql_stmt := 'BEGIN TRANSACTION ISOLATION LEVEL '
	match param.transaction_level {
		.read_uncommitted { sql_stmt += 'READ UNCOMMITTED' }
		.read_committed { sql_stmt += 'READ COMMITTED' }
		.repeatable_read { sql_stmt += 'REPEATABLE READ' }
		.serializable { sql_stmt += 'SERIALIZABLE' }
	}

	res := C.PQexec(c.conn, &char(sql_stmt.str))
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg exec error: "${e}"')
	}
}

// An aborted transaction can complete COMMIT with a ROLLBACK command tag
// and no libpq error.
fn check_commit_tag(tag string) ! {
	if tag == 'ROLLBACK' {
		return error('pg: transaction was rolled back instead of committed')
	}
	if tag != 'COMMIT' {
		return error('pg: unexpected command tag "${tag}" for COMMIT')
	}
}

// commit commits the current transaction and returns an error if PostgreSQL rolled it back.
pub fn (mut c Conn) commit() ! {
	c.ensure_active()!
	res := C.PQexec(c.conn, c'COMMIT;')
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg exec error: "${e}"')
	}
	if res == nil {
		return error('pg: no result for COMMIT')
	}
	// The tag belongs to res and remains valid until the deferred PQclear.
	tag := unsafe { C.PQcmdStatus(res).vstring() }
	check_commit_tag(tag)!
}

// rollback rolls back the current transaction on this connection.
pub fn (mut c Conn) rollback() ! {
	c.ensure_active()!
	res := C.PQexec(c.conn, c'ROLLBACK;')
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg exec error: "${e}"')
	}
}

// rollback_to rolls back to a specified savepoint on this connection.
pub fn (mut c Conn) rollback_to(savepoint string) ! {
	c.ensure_active()!
	if !savepoint.is_identifier() {
		return error('savepoint should be a identifier string')
	}
	sql_stmt := 'ROLLBACK TO SAVEPOINT ${savepoint};'
	res := C.PQexec(c.conn, &char(sql_stmt.str))
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg exec error: "${e}"')
	}
}

// savepoint creates a new savepoint on this connection.
pub fn (mut c Conn) savepoint(savepoint string) ! {
	c.ensure_active()!
	if !savepoint.is_identifier() {
		return error('savepoint should be a identifier string')
	}
	sql_stmt := 'SAVEPOINT ${savepoint};'
	res := C.PQexec(c.conn, &char(sql_stmt.str))
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg exec error: "${e}"')
	}
}

// release_savepoint releases a specified savepoint on this connection.
pub fn (mut c Conn) release_savepoint(savepoint string) ! {
	c.ensure_active()!
	if !savepoint.is_identifier() {
		return error('savepoint should be a identifier string')
	}
	sql_stmt := 'RELEASE SAVEPOINT ${savepoint};'
	res := C.PQexec(c.conn, &char(sql_stmt.str))
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg exec error: "${e}"')
	}
}

// validate checks if the connection is still usable
pub fn (mut c Conn) validate() !bool {
	c.exec_one('SELECT 1')!
	return true
}

// reset returns the connection to initial state for reuse
pub fn (mut c Conn) reset() ! {
	// Discard any result a failed/aborted command left pending, so a pooled
	// connection cannot come back with "another command is already in progress".
	c.drain_results()
}

// as_structs is a `Result` method that maps the results' rows based on the provided mapping function
pub fn (res Result) as_structs[T](mapper fn (Result, Row) !T) ![]T {
	mut typed := []T{}
	for r in res.rows {
		typed << mapper(res, r)!
	}

	return typed
}

fn quoted_channel(channel string) !string {
	if !channel.is_identifier() {
		return error('channel name should be a valid identifier')
	}
	return '"${channel}"'
}

// listen registers the connection to receive notifications on the case-sensitive channel.
// After calling this, use consume_input() and get_notification() to receive notifications.
pub fn (mut c Conn) listen(channel string) ! {
	c.ensure_active()!
	name := quoted_channel(channel)!
	sql_stmt := 'LISTEN ${name};'
	res := C.PQexec(c.conn, &char(sql_stmt.str))
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg listen error: "${e}"')
	}
}

// unlisten unregisters the connection from the case-sensitive channel.
// Use unlisten_all() to unregister from all channels.
pub fn (mut c Conn) unlisten(channel string) ! {
	c.ensure_active()!
	name := quoted_channel(channel)!
	sql_stmt := 'UNLISTEN ${name};'
	res := C.PQexec(c.conn, &char(sql_stmt.str))
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg unlisten error: "${e}"')
	}
}

// unlisten_all unregisters the connection from all notification channels.
pub fn (mut c Conn) unlisten_all() ! {
	c.ensure_active()!
	res := C.PQexec(c.conn, c'UNLISTEN *;')
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg unlisten error: "${e}"')
	}
}

// escape_literal returns `value` as a quoted PostgreSQL literal that is safe to interpolate into
// a query. Prefer parameterized queries when they can express the operation.
pub fn (mut c Conn) escape_literal(value string) !string {
	c.ensure_active()!
	escaped := C.PQescapeLiteral(c.conn, &char(value.str), uint(value.len))
	if escaped == nil {
		e := unsafe { C.PQerrorMessage(c.conn).vstring() }
		return error('pg escape_literal error: "${e}"')
	}
	result := unsafe { escaped.vstring().clone() }
	C.PQfreemem(escaped)
	return result
}

// notify sends a notification on the case-sensitive channel with an optional payload.
// All connections currently listening on that channel will receive the notification.
pub fn (mut c Conn) notify(channel string, payload string) ! {
	c.ensure_active()!
	name := quoted_channel(channel)!
	mut sql_stmt := ''
	if payload.len > 0 {
		escaped := c.escape_literal(payload)!
		sql_stmt = 'NOTIFY ${name}, ${escaped};'
	} else {
		sql_stmt = 'NOTIFY ${name};'
	}
	res := C.PQexec(c.conn, &char(sql_stmt.str))
	defer {
		C.PQclear(res)
	}
	e := unsafe { C.PQerrorMessage(c.conn).vstring() }
	if e != '' {
		c.mark_bad_if_disconnected()
		return error('pg notify error: "${e}"')
	}
}

// consume_input reads any available input from the server.
// This must be called before get_notification() to ensure pending notifications are processed.
// Returns true on success, false if there was an error reading from the connection.
pub fn (mut c Conn) consume_input() !bool {
	c.ensure_active()!
	result := C.PQconsumeInput(c.conn)
	if result == 0 {
		e := unsafe { C.PQerrorMessage(c.conn).vstring() }
		c.mark_bad_if_disconnected()
		return error('pg consume_input error: "${e}"')
	}
	return true
}

// get_notification returns the next pending notification from the server, if any.
// Returns none if there are no pending notifications.
// You should call consume_input() before this to ensure all pending notifications are available.
pub fn (mut c Conn) get_notification() ?Notification {
	c.ensure_active() or { return none }
	notify := C.PQnotifies(c.conn)
	if notify == nil {
		return none
	}
	defer {
		C.PQfreemem(notify)
	}
	// The strings are copied: the deferred PQfreemem frees the block they point into.
	return Notification{
		channel: unsafe { cstring_to_vstring(notify.relname) }
		pid:     notify.be_pid
		payload: unsafe { cstring_to_vstring(notify.extra) }
	}
}

// socket returns the file descriptor of the connection socket to the server.
// This is useful for applications that want to use select() or poll() to wait
// for notifications without blocking. Returns -1 if no valid socket.
pub fn (mut c Conn) socket() int {
	c.ensure_active() or { return -1 }
	return C.PQsocket(c.conn)
}

// interrupt asks the server to abandon the command running on this connection.
// It is meant to be called from another thread while a query blocks: PQcancel
// is the libpq entry point that is safe to use from a separate thread. It is
// best effort; the blocked call still returns when the server acknowledges the
// cancel, and the connection should be discarded afterwards.
pub fn (mut c Conn) interrupt() {
	if isnil(c.conn) {
		return
	}
	cancel := C.PQgetCancel(c.conn)
	if isnil(cancel) {
		return
	}
	defer {
		C.PQfreeCancel(cancel)
	}
	mut errbuf := [256]char{}
	C.PQcancel(cancel, &char(&errbuf[0]), i32(sizeof(errbuf)))
}

// last_id returns the latest sequence value or zero if no sequence has been used.
pub fn (mut c Conn) last_id() int {
	c.ensure_active() or { return 0 }
	query := 'SELECT LASTVAL();'
	if C.PQtransactionStatus(c.conn) != C.PQTRANS_INTRANS {
		return c.q_int(query) or { 0 }
	}
	// A missing session sequence raises an error that would abort the caller's transaction.
	point := 'v_orm_last_id'
	c.savepoint(point) or { return 0 }
	id := c.q_int(query) or {
		c.rollback_to(point) or { return 0 }
		0
	}
	c.release_savepoint(point) or { return 0 }
	return id
}
