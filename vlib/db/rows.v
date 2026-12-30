module db

import strconv
import time

// Rows is a forward-only cursor over the result of DB.query or DB.query_param_many.
//
// The current implementation materializes the result before Rows is returned:
// Driver returns fully materialized rows, so fetching is not incremental yet and
// the pooled connection is already back in the pool. The cursor API is kept
// deliberately small so an optional streaming driver capability can implement it
// later without breaking callers.
//
// Lifetime rules:
// - Call `next()` before reading a row; it returns false at the end and closes Rows.
// - `close()` is idempotent and releases the buffered rows. Use `defer { rows.close() }`.
// - Reads after `close()` return an error; `next()` after `close()` returns false.
// - Copies of a `&Rows` handle share the same cursor state.
// - Rows is not safe for concurrent use.
@[heap]
pub struct Rows {
	names []string
mut:
	rows   []DriverRow
	index  int = -1
	closed bool
}

// NullableRows is a buffered cursor returned by DB.query_nullable.
@[heap]
pub struct NullableRows {
	Rows
mut:
	nulls [][]bool
}

// next advances the cursor and releases NULL flags at the end.
pub fn (mut r NullableRows) next() bool {
	if r.Rows.next() { return true }
	r.nulls = [][]bool{}
	return false
}

// close releases the buffered rows and NULL flags.
pub fn (mut r NullableRows) close() {
	r.Rows.close()
	r.nulls = [][]bool{}
}

// nullable_row copies the current row including its SQL NULL flags.
pub fn (r &NullableRows) nullable_row() !NullableRow {
	row := r.row()!
	return NullableRow{ DriverRow: row, nulls: r.nulls[r.index].clone() }
}

// scan preserves empty text in optional strings. SQL NULL scans as none.
pub fn (r &NullableRows) scan[T](mut out T) ! {
	r.Rows.scan_fields(mut out, r.nulls)!
}

// next advances to the next row. It returns false, and closes the cursor, when
// no rows remain or when the cursor is already closed.
pub fn (mut r Rows) next() bool {
	if r.closed {
		return false
	}
	r.index++
	if r.index >= r.rows.len {
		r.close()
		return false
	}
	return true
}

// close releases the buffered rows. It is safe to call more than once.
// Reading a row through a closed cursor returns an error.
pub fn (mut r Rows) close() {
	if r.closed {
		return
	}
	r.closed = true
	r.rows = []DriverRow{}
}

// columns returns the result column names.
// It stays available after close, but is empty when the result has no rows,
// because DriverRow carries column names per row.
pub fn (r &Rows) columns() []string {
	return r.names.clone()
}

// column_index returns the position of the named column, or an error when the
// result has no such column.
pub fn (r &Rows) column_index(name string) !int {
	for i, column in r.names {
		if column == name {
			return i
		}
	}
	return error('db: column `${name}` not found; available columns: ${r.names}')
}

// row returns a copy of the current row.
pub fn (r &Rows) row() !DriverRow {
	r.ensure_current()!
	current := r.rows[r.index]
	return DriverRow{
		vals:  current.vals.clone()
		names: current.names.clone()
	}
}

// get_string returns the current row value at `index`.
// SQL NULL is already flattened to '' by Driver implementations, so it cannot
// be distinguished from an empty string here.
pub fn (r &Rows) get_string(index int) !string {
	r.ensure_current()!
	current := r.rows[r.index]
	if index < 0 || index >= current.vals.len {
		return error('db: column index ${index} is out of range; the current row has ${current.vals.len} columns')
	}
	return current.vals[index]
}

// get_int parses the value at `index` as an int. An empty value (SQL NULL or '')
// is an error; use scan into an ?int field for NULL-aware reads.
pub fn (r &Rows) get_int(index int) !int {
	return strconv.atoi(r.get_string(index)!) or {
		return rows_conversion_error(r, index, err.msg(), 'int')
	}
}

// get_i64 parses the value at `index` as an i64.
pub fn (r &Rows) get_i64(index int) !i64 {
	return strconv.atoi64(r.get_string(index)!) or {
		return rows_conversion_error(r, index, err.msg(), 'i64')
	}
}

// get_f64 parses the value at `index` as an f64. NaN and signed infinity are
// accepted, as returned by strconv.atof64.
pub fn (r &Rows) get_f64(index int) !f64 {
	return strconv.atof64(r.get_string(index)!) or {
		return rows_conversion_error(r, index, err.msg(), 'f64')
	}
}

// get_bool parses the value at `index` as a bool. It accepts the representations
// used by the built-in drivers: true/t/1 and false/f/0, case-insensitively.
pub fn (r &Rows) get_bool(index int) !bool {
	value := r.get_string(index)!
	normalized := value.to_lower()
	if normalized in ['true', 't', '1'] {
		return true
	}
	if normalized in ['false', 'f', '0'] {
		return false
	}
	return rows_conversion_error(r, index, 'unrecognized boolean `${value}`', 'bool')
}

// get_time parses the value at `index` as a time.Time. Accepted forms are:
// an integer Unix timestamp in seconds, RFC 3339, ISO 8601,
// 'YYYY-MM-DD HH:MM:SS', and 'YYYY-MM-DD'. Other layouts are an error.
// An all-digit value is read as a Unix timestamp before the date forms are tried.
pub fn (r &Rows) get_time(index int) !time.Time {
	value := r.get_string(index)!
	if value == '' {
		return rows_conversion_error(r, index, 'empty value', 'time.Time')
	}
	if unix := strconv.parse_int(value, 10, 64) {
		return time.unix(unix)
	}
	if parsed := time.parse_rfc3339(value) {
		return parsed
	}
	if parsed := time.parse_iso8601(value) {
		return parsed
	}
	if parsed := time.parse(value) {
		return parsed
	}
	return rows_conversion_error(r, index, 'unrecognized time `${value}`', 'time.Time')
}

// scan copies the current row into the fields of out. Struct field names must
// match result column names exactly; use SQL aliases (`select id as user_id`)
// when they differ. Every field of out must have a matching column, while extra
// columns are ignored.
//
// Supported field types are string, int, i64, f64, bool, time.Time, and the
// optional forms ?string, ?int, ?i64, ?f64, ?bool, ?time.Time. An empty value is
// none for optional fields. Because DriverRow only carries strings, SQL NULL and
// an empty string are indistinguishable: both become '' in a non-optional field
// and none in an optional one. Unsupported field types are reported as an error.
pub fn (r &Rows) scan[T](mut out T) ! {
	r.scan_fields(mut out, [])!
}

fn (r &Rows) scan_fields[T](mut out T, nulls [][]bool) ! {
	r.ensure_current()!
	$for field in T.fields {
		column := r.column_index(field.name) or {
			return error('db: scan: field `${field.name}` has no matching column; available columns: ${r.names}')
		}
		value := r.rows[r.index].vals[column]
		$if field.typ is string {
			out.$(field.name) = value
		} $else $if field.typ is ?string {
			is_null := if nulls.len == 0 {
				value == ''
			} else {
				nulls[r.index][column] or { false }
			}
			if is_null {
				out.$(field.name) = none
			} else {
				out.$(field.name) = value
			}
		} $else $if field.typ is int {
			out.$(field.name) = r.get_int(column)!
		} $else $if field.typ is ?int {
			if value == '' {
				out.$(field.name) = none
			} else {
				out.$(field.name) = r.get_int(column)!
			}
		} $else $if field.typ is i64 {
			out.$(field.name) = r.get_i64(column)!
		} $else $if field.typ is ?i64 {
			if value == '' {
				out.$(field.name) = none
			} else {
				out.$(field.name) = r.get_i64(column)!
			}
		} $else $if field.typ is f64 {
			out.$(field.name) = r.get_f64(column)!
		} $else $if field.typ is ?f64 {
			if value == '' {
				out.$(field.name) = none
			} else {
				out.$(field.name) = r.get_f64(column)!
			}
		} $else $if field.typ is bool {
			out.$(field.name) = r.get_bool(column)!
		} $else $if field.typ is ?bool {
			if value == '' {
				out.$(field.name) = none
			} else {
				out.$(field.name) = r.get_bool(column)!
			}
		} $else $if field.typ is time.Time {
			out.$(field.name) = r.get_time(column)!
		} $else $if field.typ is ?time.Time {
			if value == '' {
				out.$(field.name) = none
			} else {
				out.$(field.name) = r.get_time(column)!
			}
		} $else {
			return error('db: scan: unsupported type for field `${field.name}`')
		}
	}
}

fn (r &Rows) ensure_current() ! {
	if r.closed {
		return error('db: rows are closed')
	}
	if r.index < 0 || r.index >= r.rows.len {
		return error('db: no current row; call next() first')
	}
}

fn rows_column_label(r &Rows, index int) string {
	if index >= 0 && index < r.names.len {
		return 'column `${r.names[index]}`'
	}
	return 'column at index ${index}'
}

fn rows_conversion_error(r &Rows, index int, detail string, typ string) IError {
	return error('db: cannot read ${rows_column_label(r, index)} as ${typ}: ${detail}')
}
