@[has_globals]
module orm

import time

const default_tenant_filter_field_name = 'tenant_id'
const tenant_filter_attr_name = 'tenant_filter'
const tenant_field_attr_name = 'tenant_field'
const ignore_tenant_filter_attr_name = 'ignore_tenant_filter'

pub const num64 = [typeof[i64]().idx, typeof[u64]().idx]
pub const nums = [
	typeof[i8]().idx,
	typeof[i16]().idx,
	typeof[int]().idx,
	typeof[u8]().idx,
	typeof[u16]().idx,
	typeof[u32]().idx,
	typeof[bool]().idx,
]
pub const float = [
	typeof[f32]().idx,
	typeof[f64]().idx,
]
pub const type_string = typeof[string]().idx
pub const serial = -1
pub const time_ = -2
pub const enum_ = -3
pub const type_idx = {
	'i8':     typeof[i8]().idx
	'i16':    typeof[i16]().idx
	'int':    typeof[int]().idx
	'i64':    typeof[i64]().idx
	'u8':     typeof[u8]().idx
	'u16':    typeof[u16]().idx
	'u32':    typeof[u32]().idx
	'u64':    typeof[u64]().idx
	'f32':    typeof[f32]().idx
	'f64':    typeof[f64]().idx
	'bool':   typeof[bool]().idx
	'string': typeof[string]().idx
}
pub const string_max_len = 2048
pub const null_primitive = Primitive(Null{})

pub type Primitive = Null
	| bool
	| f32
	| f64
	| i16
	| i64
	| i8
	| int
	| string
	| time.Time
	| u16
	| u32
	| u64
	| u8
	| InfixType
	| []bool
	| []f32
	| []f64
	| []i16
	| []i64
	| []i8
	| []int
	| []string
	| []time.Time
	| []u16
	| []u32
	| []u64
	| []u8
	| []InfixType
	| []Primitive

pub struct Null {}

// Row represents a single result row from a raw SQL exec query.
pub struct Row {
pub mut:
	vals  []string
	names []string // column names; populated by drivers that provide them
}

pub enum OperationKind {
	neq         // !=
	eq          // ==
	gt          // >
	lt          // <
	ge          // >=
	le          // <=
	orm_like    // LIKE
	orm_ilike   // ILIKE
	is_null     // IS NULL
	is_not_null // IS NOT NULL
	in          // IN
	not_in      // NOT IN
}

pub enum MathOperationKind {
	add // +
	sub // -
	mul // *
	div // /
}

pub enum StmtKind {
	insert
	update
	delete
}

pub enum OrderType {
	asc
	desc
}

pub enum AggregateKind {
	none
	count
	sum
	avg
	min
	max
}

// JoinType represents the type of SQL JOIN operation
pub enum JoinType {
	inner      // INNER JOIN - returns only matching rows
	left       // LEFT JOIN - returns all left rows, NULL for non-matching right
	right      // RIGHT JOIN - returns all right rows, NULL for non-matching left
	full_outer // FULL OUTER JOIN - returns all rows from both tables
}

fn (jt JoinType) to_str() string {
	return match jt {
		.inner { 'INNER JOIN' }
		.left { 'LEFT JOIN' }
		.right { 'RIGHT JOIN' }
		.full_outer { 'FULL OUTER JOIN' }
	}
}

// JoinConfig holds configuration for a JOIN clause in a SELECT query
pub struct JoinConfig {
pub mut:
	kind          JoinType
	table         Table
	on_left_table string // Table from the left side of the join predicate
	on_left_col   string // Column from the left table (e.g., 'user_id')
	on_right_col  string // Column from joined table (e.g., 'id')
}

pub enum SQLDialect {
	default
	h2
	mysql
	mssql // SQL Server / T-SQL, used through db.mssql (ODBC)
	pg
	sqlite
	vsql // https://github.com/elliotchance/vsql
}

// PreloadConfig describes a to-one relationship loaded through a LEFT JOIN in
// the same SELECT, instead of a second query.
pub struct PreloadConfig {
pub mut:
	field       string   // relationship field on the parent struct
	table       Table    // related table
	lookup_col  string   // parent column holding the related key
	primary_col string   // related column the lookup points to
	fields      []string // related columns, in row order
	types       []int    // V type indexes of `fields`
}

fn (kind OperationKind) to_str() string {
	str := match kind {
		// While most SQL databases support "!=" for not equal, "<>" is the standard
		// operator.
		.neq { '<>' }
		.eq { '=' }
		.gt { '>' }
		.lt { '<' }
		.ge { '>=' }
		.le { '<=' }
		.orm_like { 'LIKE' }
		.orm_ilike { 'ILIKE' }
		.is_null { 'IS NULL' }
		.is_not_null { 'IS NOT NULL' }
		.in { 'IN' }
		.not_in { 'NOT IN' }
	}

	return str
}

fn (kind OperationKind) is_unary() bool {
	return kind in [.is_null, .is_not_null]
}

fn (kind OrderType) to_str() string {
	return match kind {
		.desc {
			'DESC'
		}
		.asc {
			'ASC'
		}
	}
}

fn (kind AggregateKind) to_str() string {
	return match kind {
		.none { '' }
		.count { 'COUNT(*)' }
		.sum { 'SUM' }
		.avg { 'AVG' }
		.min { 'MIN' }
		.max { 'MAX' }
	}
}

// Examples for QueryData in SQL: abc == 3 && b == 'test'
// => fields[abc, b]; data[3, 'test']; types[index of int, index of string]; kinds[.eq, .eq]; is_and[true];
// Every field, data, type & kind of operation in the expr share the same index in the arrays
// is_and defines how they're addicted to each other either and or or
// parentheses defines which fields will be inside ()
// auto_fields are indexes of fields where db should generate a value when absent in an insert
pub struct QueryData {
pub mut:
	fields      []string
	data        []Primitive
	types       []int
	parentheses [][]int
	kinds       []OperationKind
	auto_fields []int
	is_and      []bool
	batch_rows  int
	batch_key   string
}

// InfixType describes an arithmetic SQL expression whose right operand is referenced.
pub struct InfixType {
pub:
	name     string
	operator MathOperationKind
	right    &Primitive
}

pub struct Table {
pub mut:
	name    string
	attrs   []VAttribute
	fields  []string // struct field names, used to skip scope filters that don't apply
	columns []string // SQL column names (parallel to fields), used for SQL generation
}

// new_table creates a Table with the given name and attributes.
// Prefer using this constructor over positional initialization,
// as new fields may be added to Table in future versions.
pub fn new_table(name string, attrs []VAttribute) Table {
	return Table{
		name:  name
		attrs: attrs
	}
}

pub struct TableField {
pub mut:
	name        string
	typ         int
	nullable    bool
	default_val string
	attrs       []VAttribute
	is_arr      bool
}

// table - Table struct
// aggregate_kind - Select rows or return a single aggregate value
// has_where - Select all or use a where expr
// has_order - Order the results
// order - Name of the column which will be ordered
// order_type - Type of order (asc, desc)
// has_limit - Limits the output data
// primary - Name of the primary field
// has_offset - Add an offset to the result
// fields - Fields to select
// types - Types to select
// joins - JOIN clauses for this query
pub struct SelectConfig {
pub mut:
	table           Table
	aggregate_kind  AggregateKind
	aggregate_field string
	has_where       bool
	has_order       bool
	order           string
	order_type      OrderType
	has_limit       bool
	primary         string = 'id' // should be set if primary is different than 'id' and 'has_limit' is false
	has_offset      bool
	has_distinct    bool
	fields          []string
	select_exprs    []string
	types           []int
	joins           []JoinConfig    // JOIN clauses for this query
	preloads        []PreloadConfig // to-one relationships joined into this query
}

struct TenantFilterState {
mut:
	enabled            bool
	field_name         string
	has_current_tenant bool
	current_tenant     Primitive
}

struct TenantFilterScopeState {
	enabled            bool
	has_current_tenant bool
	current_tenant     Primitive
}

@[deprecated: 'use `orm.DataScope` and `orm.new_db()` for per-instance request-level filtering']
@[deprecated_after: '2027-06-08']
pub struct TenantFilterConfig {
pub:
	enabled    bool   = true
	field_name string = default_tenant_filter_field_name
}

__global tenant_filter_state = TenantFilterState{
	enabled:            false
	field_name:         default_tenant_filter_field_name
	has_current_tenant: false
	current_tenant:     null_primitive
}

// Interfaces gets called from the backend and can be implemented
// Since the orm supports arrays aswell, they have to be returned too.
// A row is represented as []Primitive, where the data is connected to the fields of the struct by their
// index. The indices are mapped with the SelectConfig.field array. This is the mapping for a struct.
// To have an array, there has to be an array of structs, basically [][]Primitive
//
// Every function without last_id() returns an optional, which returns an error if present
// last_id returns the last inserted id of the db
pub interface Connection {
mut:
	select(config SelectConfig, data QueryData, where QueryData) ![][]Primitive
	insert(table Table, data QueryData) !
	update(table Table, data QueryData, where QueryData) !
	delete(table Table, where QueryData) !
	create(table Table, fields []TableField) !
	drop(table Table) !
	last_id() int
	execute(query string) ![]Row
}

// TransactionalConnection extends Connection with transaction primitives.
pub interface TransactionalConnection {
	Connection
mut:
	orm_begin() !
	orm_commit() !
	orm_rollback() !
	orm_savepoint(name string) !
	orm_rollback_to(name string) !
	orm_release_savepoint(name string) !
}

// TransactionStateConnection is implemented by drivers that can report whether a
// transaction is already open on the connection. The ORM wraps a parent insert and
// its child inserts in one transaction only on such connections, and only when no
// transaction is open, so it never nests a BEGIN inside a transaction that the caller
// opened with the driver's own API (e.g. `db.begin()` or `db.exec('BEGIN')`).
pub interface TransactionStateConnection {
	orm_in_transaction() bool
}

// configure_tenant_filter configures the global ORM tenant filter behavior.
@[deprecated: 'use `orm.DataScope` and `orm.new_db()` for per-instance request-level filtering']
@[deprecated_after: '2027-06-08']
pub fn configure_tenant_filter(config TenantFilterConfig) {
	tenant_filter_state.enabled = config.enabled
	tenant_filter_state.field_name = normalize_tenant_filter_field_name(config.field_name)
}

// set_tenant_filter_enabled enables or disables global tenant filtering.
@[deprecated: 'use `orm.DataScope` and `orm.new_db()` for per-instance request-level filtering']
@[deprecated_after: '2027-06-08']
pub fn set_tenant_filter_enabled(enabled bool) {
	tenant_filter_state.enabled = enabled
}

// set_current_tenant_id sets the current tenant id used by global tenant filtering.
@[deprecated: 'use `orm.DataScope` and `orm.new_db()` for per-instance request-level filtering']
@[deprecated_after: '2027-06-08']
pub fn set_current_tenant_id(tenant_id Primitive) {
	if tenant_id is Null {
		clear_current_tenant_id()
		return
	}
	tenant_filter_state.has_current_tenant = true
	tenant_filter_state.current_tenant = tenant_id
}

// clear_current_tenant_id clears the current tenant id used by global tenant filtering.
@[deprecated: 'use `orm.DataScope` and `orm.new_db()` for per-instance request-level filtering']
@[deprecated_after: '2027-06-08']
pub fn clear_current_tenant_id() {
	tenant_filter_state.has_current_tenant = false
	tenant_filter_state.current_tenant = null_primitive
}

// with_tenant executes `callback` with a temporary tenant id and enabled tenant filtering.
@[deprecated: 'use `orm.DataScope` and `orm.new_db()` for per-instance request-level filtering']
@[deprecated_after: '2027-06-08']
pub fn with_tenant[T](tenant_id Primitive, callback fn () !T) !T {
	saved := tenant_filter_scope_snapshot()
	tenant_filter_state.enabled = true
	tenant_filter_state.has_current_tenant = true
	tenant_filter_state.current_tenant = tenant_id
	defer {
		tenant_filter_scope_restore(saved)
	}
	return callback()
}

// with_tenant_value executes `callback` with a temporary tenant id and enabled tenant filtering.
@[deprecated: 'use `orm.DataScope` and `orm.new_db()` for per-instance request-level filtering']
@[deprecated_after: '2027-06-08']
pub fn with_tenant_value[T](tenant_id Primitive, callback fn () T) T {
	saved := tenant_filter_scope_snapshot()
	tenant_filter_state.enabled = true
	tenant_filter_state.has_current_tenant = true
	tenant_filter_state.current_tenant = tenant_id
	defer {
		tenant_filter_scope_restore(saved)
	}
	return callback()
}

// without_tenant_filter executes `callback` with tenant filtering temporarily disabled.
@[deprecated: 'use `orm.DB.unscoped()` for per-instance scope bypass']
@[deprecated_after: '2027-06-08']
pub fn without_tenant_filter[T](callback fn () !T) !T {
	saved := tenant_filter_scope_snapshot()
	tenant_filter_state.enabled = false
	defer {
		tenant_filter_scope_restore(saved)
	}
	return callback()
}

// without_tenant_filter_value executes `callback` with tenant filtering temporarily disabled.
@[deprecated: 'use `orm.DB.unscoped()` for per-instance scope bypass']
@[deprecated_after: '2027-06-08']
pub fn without_tenant_filter_value[T](callback fn () T) T {
	saved := tenant_filter_scope_snapshot()
	tenant_filter_state.enabled = false
	defer {
		tenant_filter_scope_restore(saved)
	}
	return callback()
}

// apply_tenant_filter appends the configured tenant filter condition to `where`.
pub fn apply_tenant_filter(table Table, where QueryData) QueryData {
	if !tenant_filter_state.enabled || !tenant_filter_state.has_current_tenant {
		return where
	}
	if table_ignores_tenant_filter(table) {
		return where
	}
	tenant_field_name := table_tenant_filter_field_name(table)
	if tenant_field_name == '' || tenant_field_name in where.fields {
		return where
	}
	mut where_with_tenant := clone_query_data(where)
	original_fields_len := where_with_tenant.fields.len
	if original_fields_len > 1 {
		// Preserve original WHERE precedence before appending `AND tenant = ...`.
		where_with_tenant.parentheses << [0, original_fields_len - 1]
	}
	if original_fields_len > 0 {
		where_with_tenant.is_and << true
	}
	where_with_tenant.fields << tenant_field_name
	where_with_tenant.data << tenant_filter_state.current_tenant
	where_with_tenant.types << tenant_filter_primitive_type(tenant_filter_state.current_tenant)
	where_with_tenant.kinds << .eq
	return where_with_tenant
}

fn tenant_filter_scope_snapshot() TenantFilterScopeState {
	return TenantFilterScopeState{
		enabled:            tenant_filter_state.enabled
		has_current_tenant: tenant_filter_state.has_current_tenant
		current_tenant:     tenant_filter_state.current_tenant
	}
}

fn tenant_filter_scope_restore(saved TenantFilterScopeState) {
	tenant_filter_state.enabled = saved.enabled
	tenant_filter_state.has_current_tenant = saved.has_current_tenant
	tenant_filter_state.current_tenant = saved.current_tenant
}

fn normalize_tenant_filter_field_name(field_name string) string {
	name := trim_attr_arg(field_name)
	if name == '' {
		return default_tenant_filter_field_name
	}
	return name
}

fn trim_attr_arg(arg string) string {
	mut out := arg.trim_space()
	if out.len >= 2 && ((out.starts_with("'") && out.ends_with("'"))
		|| (out.starts_with('"') && out.ends_with('"'))) {
		out = out[1..out.len - 1].trim_space()
	}
	return out
}

fn tenant_filter_array_primitive_type[T](value []T) int {
	if value.len > 0 {
		first := value[0]
		return tenant_filter_primitive_type(Primitive(first))
	}
	return type_idx['int']
}

fn tenant_filter_primitive_type(value Primitive) int {
	return match value {
		bool {
			type_idx['bool']
		}
		i8 {
			type_idx['i8']
		}
		i16 {
			type_idx['i16']
		}
		int {
			type_idx['int']
		}
		i64 {
			type_idx['i64']
		}
		u8 {
			type_idx['u8']
		}
		u16 {
			type_idx['u16']
		}
		u32 {
			type_idx['u32']
		}
		u64 {
			type_idx['u64']
		}
		f32 {
			type_idx['f32']
		}
		f64 {
			type_idx['f64']
		}
		string {
			type_string
		}
		time.Time {
			time_
		}
		Null {
			type_idx['int']
		}
		InfixType {
			tenant_filter_primitive_type(value.right)
		}
		[]Primitive {
			if value.len > 0 {
				tenant_filter_primitive_type(value[0])
			} else {
				type_idx['int']
			}
		}
		[]bool {
			tenant_filter_array_primitive_type(value)
		}
		[]f32 {
			tenant_filter_array_primitive_type(value)
		}
		[]f64 {
			tenant_filter_array_primitive_type(value)
		}
		[]i16 {
			tenant_filter_array_primitive_type(value)
		}
		[]i64 {
			tenant_filter_array_primitive_type(value)
		}
		[]i8 {
			tenant_filter_array_primitive_type(value)
		}
		[]int {
			tenant_filter_array_primitive_type(value)
		}
		[]string {
			tenant_filter_array_primitive_type(value)
		}
		[]time.Time {
			tenant_filter_array_primitive_type(value)
		}
		[]u16 {
			tenant_filter_array_primitive_type(value)
		}
		[]u32 {
			tenant_filter_array_primitive_type(value)
		}
		[]u64 {
			tenant_filter_array_primitive_type(value)
		}
		[]u8 {
			tenant_filter_array_primitive_type(value)
		}
		[]InfixType {
			tenant_filter_array_primitive_type(value)
		}
	}
}

fn table_tenant_filter_field_name(table Table) string {
	mut field_name := tenant_filter_state.field_name
	for attr in table.attrs {
		if attr_name_matches(attr.name, tenant_field_attr_name) && attr.has_arg {
			override_field_name := trim_attr_arg(attr.arg)
			if override_field_name != '' {
				field_name = override_field_name
			}
		}
	}
	return normalize_tenant_filter_field_name(field_name)
}

fn table_ignores_tenant_filter(table Table) bool {
	for attr in table.attrs {
		if attr_name_matches(attr.name, ignore_tenant_filter_attr_name) {
			if !attr.has_arg {
				return true
			}
			if is_enabled := parse_bool_attr(attr.arg) {
				return is_enabled
			}
			return true
		}
		if attr_name_matches(attr.name, tenant_filter_attr_name) && attr.has_arg {
			if is_enabled := parse_bool_attr(attr.arg) {
				return !is_enabled
			}
		}
	}
	return false
}

fn attr_name_matches(name string, expected string) bool {
	return name == expected || name.ends_with('.${expected}')
}

fn parse_bool_attr(raw string) ?bool {
	value := trim_attr_arg(raw).to_lower()
	return match value {
		'1', 'true', 'yes', 'on' {
			true
		}
		'0', 'false', 'no', 'off' {
			false
		}
		else {
			none
		}
	}
}

// primitive_type returns the type index for a Primitive value.
fn primitive_type(value Primitive) int {
	return match value {
		bool {
			type_idx['bool']
		}
		i8 {
			type_idx['i8']
		}
		i16 {
			type_idx['i16']
		}
		int {
			type_idx['int']
		}
		i64 {
			type_idx['i64']
		}
		u8 {
			type_idx['u8']
		}
		u16 {
			type_idx['u16']
		}
		u32 {
			type_idx['u32']
		}
		u64 {
			type_idx['u64']
		}
		f32 {
			type_idx['f32']
		}
		f64 {
			type_idx['f64']
		}
		string {
			type_string
		}
		time.Time {
			time_
		}
		Null {
			type_idx['int']
		}
		InfixType {
			primitive_type(value.right)
		}
		[]Primitive {
			if value.len > 0 {
				primitive_type(value[0])
			} else {
				type_idx['int']
			}
		}
		[]bool {
			if value.len > 0 {
				type_idx['bool']
			} else {
				type_idx['int']
			}
		}
		[]f32 {
			if value.len > 0 {
				type_idx['f32']
			} else {
				type_idx['int']
			}
		}
		[]f64 {
			if value.len > 0 {
				type_idx['f64']
			} else {
				type_idx['int']
			}
		}
		[]i16 {
			if value.len > 0 {
				type_idx['i16']
			} else {
				type_idx['int']
			}
		}
		[]i64 {
			if value.len > 0 {
				type_idx['i64']
			} else {
				type_idx['int']
			}
		}
		[]i8 {
			if value.len > 0 {
				type_idx['i8']
			} else {
				type_idx['int']
			}
		}
		[]int {
			if value.len > 0 {
				type_idx['int']
			} else {
				type_idx['int']
			}
		}
		[]string {
			if value.len > 0 {
				type_string
			} else {
				type_idx['int']
			}
		}
		[]time.Time {
			if value.len > 0 {
				time_
			} else {
				type_idx['int']
			}
		}
		[]u16 {
			if value.len > 0 {
				type_idx['u16']
			} else {
				type_idx['int']
			}
		}
		[]u32 {
			if value.len > 0 {
				type_idx['u32']
			} else {
				type_idx['int']
			}
		}
		[]u64 {
			if value.len > 0 {
				type_idx['u32']
			} else {
				type_idx['int']
			}
		}
		[]u8 {
			if value.len > 0 {
				type_idx['u8']
			} else {
				type_idx['int']
			}
		}
		[]InfixType {
			if value.len > 0 {
				primitive_type(value[0].right)
			} else {
				type_idx['int']
			}
		}
	}
}

fn clone_query_data(data QueryData) QueryData {
	return QueryData{
		fields:      data.fields.clone()
		data:        data.data.clone()
		types:       data.types.clone()
		parentheses: data.parentheses.map(it.clone())
		kinds:       data.kinds.clone()
		auto_fields: data.auto_fields.clone()
		is_and:      data.is_and.clone()
		batch_rows:  data.batch_rows
		batch_key:   data.batch_key
	}
}

// Generates an sql stmt, from universal parameter
// q - The quotes character, which can be different in every type, so it's variable
// num - Stmt uses nums at prepared statements (? or ?1)
// qm - Character for prepared statement (qm for question mark, as in sqlite)
// start_pos - When num is true, it's the start position of the counter
pub fn orm_stmt_gen(sql_dialect SQLDialect, table Table, q string, kind StmtKind, num bool, qm string,
	start_pos int, data QueryData, where QueryData) (string, QueryData) {
	mut str := ''
	mut c := PlaceholderCounter{
		position: start_pos
	}
	insert_data := prepare_insert_query_data(data)

	match kind {
		.insert {
			row_count := if insert_data.batch_rows > 0 { insert_data.batch_rows } else { 1 }
			mut values := []string{}
			mut select_fields := []string{}
			are_values_empty := insert_data.fields.len == 0

			for column_name in insert_data.fields {
				select_fields << '${q}${column_name}${q}'
			}
			if !are_values_empty {
				for _ in 0 .. row_count {
					mut row_values := []string{}
					for _ in insert_data.fields {
						row_values << factory_insert_qm_value(num, qm, c.position)
						c.position++
					}
					values << '(${row_values.join(', ')})'
				}
			}

			str += 'INSERT INTO ${q}${table.name}${q} '

			if are_values_empty {
				if row_count == 1 && sql_dialect in [.sqlite, .pg, .h2, .mssql] {
					str += 'DEFAULT VALUES'
				} else {
					str += '() VALUES '
					str += []string{len: row_count, init: '()'}.join(', ')
				}
			} else {
				str += '('
				str += select_fields.join(', ')
				str += ') VALUES '
				str += values.join(', ')
			}
		}
		.update {
			str += 'UPDATE ${q}${table.name}${q} SET '
			if data.batch_rows > 0 {
				for i, field in data.fields {
					str += '${q}${field}${q} = CASE ${q}${data.batch_key}${q} '
					for _ in 0 .. data.batch_rows {
						str += 'WHEN ${qm}'
						if num {
							str += '${c.position}'
							c.position++
						}
						str += ' THEN ${qm}'
						if num {
							str += '${c.position}'
							c.position++
						}
						str += ' '
					}
					str += 'ELSE ${q}${field}${q} END'
					if i < data.fields.len - 1 {
						str += ', '
					}
				}
			} else {
				for i, field in data.fields {
					str += '${q}${field}${q} = '
					if data.data.len > i {
						d := data.data[i]
						if d is InfixType {
							op := match d.operator {
								.add {
									'+'
								}
								.sub {
									'-'
								}
								.mul {
									'*'
								}
								.div {
									'/'
								}
							}

							// vsql folds an undelimited name to upper case.
							column := if sql_dialect == .vsql {
								'${q}${d.name}${q}'
							} else {
								d.name
							}
							str += '${column} ${op} ${qm}'
						} else {
							str += '${qm}'
						}
					} else {
						str += '${qm}'
					}
					if num {
						str += '${c.position}'
						c.position++
					}
					if i < data.fields.len - 1 {
						str += ', '
					}
				}
			}
			str += ' WHERE '
		}
		.delete {
			str += 'DELETE FROM ${q}${table.name}${q} WHERE '
		}
	}

	// where
	if kind == .update || kind == .delete {
		str += gen_where_clause(where, q, qm, num, mut c)
	}
	str += ';'
	$if trace_orm_stmt ? {
		eprintln('> orm_stmt sql_dialect: ${sql_dialect} | table: ${table.name} | kind: ${kind} | query: ${str}')
	}
	$if trace_orm ? {
		eprintln('> orm: ${str}')
	}
	returned_data := if kind == .insert { insert_data } else { data }

	return str, returned_data
}

fn prepare_insert_query_data(data QueryData) QueryData {
	mut prepared := QueryData{
		batch_rows:  data.batch_rows
		batch_key:   data.batch_key
		parentheses: data.parentheses.clone()
		is_and:      data.is_and.clone()
	}
	mut included_indexes := []int{}
	if data.batch_rows > 0 && data.fields.len > 0 {
		for i, column_name in data.fields {
			mut skip_auto_field := i in data.auto_fields
			if skip_auto_field {
				for row in 0 .. data.batch_rows {
					data_idx := row * data.fields.len + i
					if data_idx >= data.data.len
						|| !should_skip_insert_auto_field(data.data[data_idx]) {
						skip_auto_field = false
						break
					}
				}
			}
			if skip_auto_field {
				continue
			}
			prepared.fields << column_name
			if i < data.types.len {
				prepared.types << data.types[i]
			}
			if i < data.kinds.len {
				prepared.kinds << data.kinds[i]
			}
			if i in data.auto_fields {
				prepared.auto_fields << prepared.fields.len - 1
			}
			included_indexes << i
		}
		for row in 0 .. data.batch_rows {
			for i in included_indexes {
				data_idx := row * data.fields.len + i
				if data_idx < data.data.len {
					prepared.data << data.data[data_idx]
				}
			}
		}
		return prepared
	}
	for i, column_name in data.fields {
		if i >= data.data.len {
			prepared.fields << column_name
			if i < data.types.len {
				prepared.types << data.types[i]
			}
			if i < data.kinds.len {
				prepared.kinds << data.kinds[i]
			}
			if i in data.auto_fields {
				prepared.auto_fields << prepared.fields.len - 1
			}
			continue
		}
		if i in data.auto_fields && should_skip_insert_auto_field(data.data[i]) {
			continue
		}
		prepared.fields << column_name
		prepared.data << data.data[i]
		if i < data.types.len {
			prepared.types << data.types[i]
		}
		if i < data.kinds.len {
			prepared.kinds << data.kinds[i]
		}
		if i in data.auto_fields {
			prepared.auto_fields << prepared.fields.len - 1
		}
	}
	return prepared
}

fn should_skip_insert_auto_field(value Primitive) bool {
	mut x := value
	return match mut x {
		Null { true }
		string { x == '' }
		i8, i16, int, i64, u8, u16, u32, u64 { u64(x) == 0 }
		f32, f64 { f64(x) == 0 }
		time.Time { x == time.Time{} }
		bool { !x }
		else { false }
	}
}

fn build_upsert_where(data QueryData, conflict_groups [][]string) !QueryData {
	mut field_indexes := map[string]int{}
	for i, field in data.fields {
		field_indexes[field] = i
	}
	mut where := QueryData{}
	for group in conflict_groups {
		if group.len == 0 {
			continue
		}
		start := where.fields.len
		if start > 0 {
			where.is_and << false
		}
		for i, field_name in group {
			idx := field_indexes[field_name] or {
				return error('${@FN}(): missing conflict field `${field_name}` in upsert data')
			}
			if idx >= data.data.len {
				return error('${@FN}(): missing conflict value for `${field_name}` in upsert data')
			}
			where.fields << field_name
			where.data << data.data[idx]
			where.kinds << .eq
			if i > 0 {
				where.is_and << true
			}
		}
		if group.len > 1 {
			where.parentheses << [start, where.fields.len - 1]
		}
	}
	return where
}

fn upsert_conflict_groups(data QueryData, conflict_groups [][]string) [][]string {
	mut present_fields := map[string]bool{}
	for field in data.fields {
		present_fields[field] = true
	}
	mut usable := [][]string{}
	for group in conflict_groups {
		if group.len == 0 {
			continue
		}
		mut ok := true
		for field_name in group {
			if field_name !in present_fields {
				ok = false
				break
			}
		}
		if ok {
			usable << group
		}
	}
	return usable
}

pub struct UpsertData {
pub:
	valid bool
pub mut:
	insert_data QueryData
	where       QueryData
}

// prepare_upsert resolves the filtered insert data and the conflict `WHERE` clause for an upsert.
pub fn prepare_upsert(data QueryData, conflict_groups [][]string) UpsertData {
	insert_data := prepare_insert_query_data(data)
	usable_groups := upsert_conflict_groups(insert_data, conflict_groups)
	if usable_groups.len == 0 {
		return UpsertData{
			insert_data: insert_data
		}
	}
	where := build_upsert_where(insert_data, usable_groups) or {
		return UpsertData{
			insert_data: insert_data
		}
	}
	return UpsertData{
		valid:       true
		insert_data: insert_data
		where:       where
	}
}

// upsert_count converts a `select count(*)` ORM result into an integer count.
pub fn upsert_count(result [][]Primitive) int {
	if result.len == 0 || result[0].len == 0 {
		return 0
	}
	count_val := result[0][0]
	return match count_val {
		int { count_val }
		i64 { int(count_val) }
		u64 { int(count_val) }
		else { 0 }
	}
}

// upsert_missing_conflict_error returns the standard missing-conflict error for SQL upserts.
pub fn upsert_missing_conflict_error(table Table) ! {
	return error('upsert(): table `${table.name}` needs at least one primary or unique field with a concrete value')
}

// upsert_ambiguous_error returns the standard ambiguous-match error for SQL upserts.
pub fn upsert_ambiguous_error(table Table) ! {
	return error('upsert(): upsert on table `${table.name}` matched multiple rows')
}

// Generates an sql select stmt, from universal parameter
// orm - See SelectConfig
// q, num, qm, start_pos - see orm_stmt_gen
// where - See QueryData
pub fn orm_select_gen(cfg SelectConfig, q string, num bool, qm string, start_pos int, where QueryData) string {
	return orm_select_gen_with_dialect(.default, cfg, q, num, qm, start_pos, where)
}

// orm_select_gen_with_dialect generates a select stmt like orm_select_gen, in the spelling of
// `sql_dialect`. For `.vsql`, a limit and an offset use the SQL standard
// `OFFSET n ROWS FETCH FIRST n ROWS ONLY`; their placeholders keep the numbering of
// `LIMIT n OFFSET n`, so pass `num: true` when both are present.
pub fn orm_select_gen_with_dialect(sql_dialect SQLDialect, cfg SelectConfig, q string, num bool, qm string,
	start_pos int, where QueryData) string {
	mut str := 'SELECT '

	if cfg.has_distinct {
		str += 'DISTINCT '
	}

	if cfg.aggregate_kind != .none {
		if cfg.aggregate_kind == .count {
			str += cfg.aggregate_kind.to_str()
		} else {
			str += '${cfg.aggregate_kind.to_str()}(${gen_qualified_field(cfg.aggregate_field, q)})'
		}
	} else {
		for i, field in cfg.fields {
			select_expr := if cfg.select_exprs.len > i && cfg.select_exprs[i] != '' {
				cfg.select_exprs[i]
			} else {
				field
			}
			if select_expr == field {
				if cfg.preloads.len > 0 {
					str += '${q}${cfg.table.name}${q}.${q}${field}${q}'
				} else {
					str += '${q}${field}${q}'
				}
			} else if select_expr.contains(table_qualified_field_separator) {
				str += gen_qualified_field(select_expr, q)
			} else {
				str += select_expr
			}
			if i < cfg.fields.len - 1 {
				str += ', '
			}
		}
		mut has_column := cfg.fields.len > 0
		for preload in cfg.preloads {
			for field in preload.fields {
				if has_column {
					str += ', '
				}
				has_column = true
				str += '${q}${preload.table.name}${q}.${q}${field}${q}'
			}
		}
	}

	str += ' FROM ${q}${cfg.table.name}${q}'

	// Generate JOIN clauses
	for join in cfg.joins {
		left_table := if join.on_left_table.len > 0 { join.on_left_table } else { cfg.table.name }
		str += ' ${join.kind.to_str()} ${q}${join.table.name}${q}'
		str += ' ON ${q}${left_table}${q}.${q}${join.on_left_col}${q}'
		str += ' = ${q}${join.table.name}${q}.${q}${join.on_right_col}${q}'
	}
	for preload in cfg.preloads {
		if cfg.joins.any(it.table.name == preload.table.name) {
			continue
		}
		str += ' LEFT JOIN ${q}${preload.table.name}${q}'
		str += ' ON ${q}${cfg.table.name}${q}.${q}${preload.lookup_col}${q}'
		str += ' = ${q}${preload.table.name}${q}.${q}${preload.primary_col}${q}'
	}

	mut c := PlaceholderCounter{
		position: start_pos
	}

	if cfg.has_where {
		str += ' WHERE '
		$if trace_orm_where ? {
			eprintln('> orm_select_gen: where.fields.len = ${where.fields.len}')
			eprintln('> orm_select_gen: where.kinds.len = ${where.kinds.len}')
			for i, field in where.fields {
				eprintln('> orm_select_gen: field[${i}] = ${field}')
			}
		}
		str += gen_where_clause(qualified_where_fields(cfg, where), q, qm, num, mut c)
	}

	// Note: do not order, if the user did not want it explicitly,
	// ordering is *slow*, especially if there are no indexes!
	if cfg.has_order {
		str += ' ORDER BY '
		order_field := if cfg.preloads.len > 0
			&& !cfg.order.contains(table_qualified_field_separator) {
			table_qualified_field(cfg.table.name, cfg.order)
		} else {
			cfg.order
		}
		str += gen_qualified_field(order_field, q) + ' '
		str += cfg.order_type.to_str()
	}

	mut limit_qm := ''
	if cfg.has_limit {
		limit_qm = qm
		if num {
			limit_qm += '${c.position}'
			c.position++
		}
	}
	mut offset_qm := ''
	if cfg.has_offset {
		offset_qm = qm
		if num {
			offset_qm += '${c.position}'
			c.position++
		}
	}
	if sql_dialect == .vsql {
		if cfg.has_offset {
			str += ' OFFSET ${offset_qm} ROWS'
		}
		if cfg.has_limit {
			str += ' FETCH FIRST ${limit_qm} ROWS ONLY'
		}
	} else if sql_dialect == .mssql {
		// T-SQL spells limiting as OFFSET/FETCH NEXT and requires an ORDER BY.
		// The offset marker comes first in the statement, so a driver binding
		// positional markers must bind the offset value before the limit value.
		if cfg.has_limit || cfg.has_offset {
			if !cfg.has_order {
				// DISTINCT requires each ordering expression to appear in the select list.
				str += if cfg.has_distinct { ' ORDER BY 1' } else { ' ORDER BY (SELECT NULL)' }
			}
			offset_value := if cfg.has_offset { offset_qm } else { '0' }
			str += ' OFFSET ${offset_value} ROWS'
			if cfg.has_limit {
				str += ' FETCH NEXT ${limit_qm} ROWS ONLY'
			}
		}
	} else {
		if cfg.has_limit {
			str += ' LIMIT ${limit_qm}'
		}
		if cfg.has_offset {
			if !cfg.has_limit {
				if sql_dialect == .sqlite {
					str += ' LIMIT -1'
				} else if sql_dialect == .mysql {
					str += ' LIMIT 18446744073709551615'
				}
			}
			str += ' OFFSET ${offset_qm}'
		}
	}

	str += ';'
	$if trace_orm_query ? {
		eprintln('> orm_query: ${str}')
	}
	$if trace_orm ? {
		eprintln('> orm: ${str}')
	}
	return str
}

const table_qualified_field_separator = '::v_orm_table::'

struct PlaceholderCounter {
mut:
	position int
}

fn table_qualified_field(table_name string, column_name string) string {
	return '${table_name}${table_qualified_field_separator}${column_name}'
}

// qualified_where_fields qualifies unqualified parent columns when a preload
// join could make them ambiguous.
fn qualified_where_fields(cfg SelectConfig, where QueryData) QueryData {
	if cfg.preloads.len == 0 {
		return where
	}
	mut qualified := where
	qualified.fields = where.fields.map(if it.contains(table_qualified_field_separator) {
		it
	} else {
		table_qualified_field(cfg.table.name, it)
	})
	return qualified
}

fn gen_where_clause(where QueryData, q string, qm string, num bool, mut c PlaceholderCounter) string {
	mut str := ''
	mut data_idx := 0
	for i, field in where.fields {
		current_pre_par := where.parentheses.count(it[0] == i)
		current_post_par := where.parentheses.count(it[1] == i)

		if current_pre_par > 0 {
			str += ' ( '.repeat(current_pre_par)
		}
		expand_array := where.kinds[i] in [.in, .not_in]!
		array_len := if expand_array && where.data.len > data_idx {
			primitive_array_len(where.data[data_idx])
		} else {
			-1
		}
		if expand_array && array_len == 0 {
			// An empty IN list matches no rows; an empty NOT IN list matches
			// every row. `IN ()` is a syntax error on most engines.
			str += if where.kinds[i] == .not_in { '1 = 1' } else { '1 = 0' }
			data_idx++
		} else {
			str += gen_qualified_field(field, q) + ' ${where.kinds[i].to_str()}'
			if !where.kinds[i].is_unary() {
				if array_len >= 0 {
					mut tmp := []string{len: array_len}
					for j in 0 .. array_len {
						tmp[j] = '${qm}'
						if num {
							tmp[j] += '${c.position}'
							c.position++
						}
					}
					str += ' (${tmp.join(', ')})'
				} else {
					str += ' ${qm}'
					if num {
						str += '${c.position}'
						c.position++
					}
				}
				data_idx++
			}
		}
		if current_post_par > 0 {
			str += ' ) '.repeat(current_post_par)
		}
		if i < where.fields.len - 1 {
			if where.is_and[i] {
				str += ' AND '
			} else {
				str += ' OR '
			}
		}
	}
	return str
}

// gen_qualified_field renders a field name with the given quote character q.
// Table-qualified fields use an internal marker so embedded ORM column names
// containing dots (e.g. `Coordinates.latitude`) stay single quoted identifiers.
fn gen_qualified_field(field string, q string) string {
	if idx := field.index(table_qualified_field_separator) {
		column_start := idx + table_qualified_field_separator.len
		return '${q}${field[..idx]}${q}.${q}${field[column_start..]}${q}'
	}
	return '${q}${field}${q}'
}

// Generates an sql table stmt, from universal parameter
// table - Table struct
// q - see orm_stmt_gen
// defaults - enables default values in stmt
// def_unique_len - sets default unique length for texts
// fields - See TableField
// sql_from_v - Function which maps type indices to sql type names
// alternative - Needed for msdb
fn parse_table_attr_fields(table Table, attr VAttribute, valid_sql_field_names []string) ![]string {
	if attr.arg == '' || attr.kind != .string {
		return error("${attr.name} attribute needs to be in the format [${attr.name}: 'f1, f2, f3']")
	}
	mut attr_fields := []string{}
	for raw_field_name in attr.arg.split(',') {
		field_name := raw_field_name.trim_space()
		if field_name == '' {
			return error("${attr.name} attribute needs to be in the format [${attr.name}: 'f1, f2, f3']")
		}
		if field_name !in valid_sql_field_names {
			return error("table `${table.name}` has no field's name: `${field_name}`")
		}
		if field_name !in attr_fields {
			attr_fields << field_name
		}
	}
	return attr_fields
}

// sql_string_literal renders `value` as a quoted SQL string literal.
// Doubling single quotes is standard SQL, and is understood by every dialect.
//
// A backslash has no single MySQL spelling: with the default sql_mode it escapes
// the next character, so `C:\tmp` has to be written `C:\\tmp`, while under
// NO_BACKSLASH_ESCAPES that same text is two literal backslashes. orm_table_gen()
// generates DDL without a connection and cannot know the server's mode, so rather
// than silently storing one or two backslashes depending on it, a backslash in a
// MySQL string literal default is rejected.
fn sql_string_literal(sql_dialect SQLDialect, value string) !string {
	if sql_dialect == .mysql && value.contains('\\') {
		return error('orm: a backtick delimited `default:` value cannot contain a backslash on MySQL, because its meaning depends on the NO_BACKSLASH_ESCAPES sql_mode of the server; use `sql_type` with an explicit DEFAULT clause instead')
	}
	return "'" + value.replace("'", "''") + "'"
}

// sql_comment_literal renders a table or column comment as a quoted SQL string literal.
// Doubling single quotes works in every dialect and in every MySQL sql_mode, while a
// backslash does not escape a quote in standard SQL. Backslashes are passed through.
fn sql_comment_literal(comment string) string {
	return "'" + comment.replace("'", "''") + "'"
}

// orm_table_gen generates the SQL that creates `table` for the given dialect.
pub fn orm_table_gen(sql_dialect SQLDialect, table Table, q string, defaults bool, def_unique_len int, fields []TableField, sql_from_v fn (int) !string,
	alternative bool) !string {
	statements := orm_table_statements(sql_dialect, table, q, defaults, def_unique_len, fields,
		sql_from_v, alternative)!
	return statements.join('\n')
}

// orm_table_statements generates the CREATE TABLE statement followed by any
// comments and indexes. Each statement includes its terminating semicolon.
pub fn orm_table_statements(sql_dialect SQLDialect, table Table, q string, defaults bool, def_unique_len int, fields []TableField, sql_from_v fn (int) !string,
	alternative bool) ![]string {
	// vsql has no `IF NOT EXISTS`: its driver looks the table up before creating it.
	mut str := if sql_dialect == .vsql {
		'CREATE TABLE ${q}${table.name}${q} ('
	} else {
		'CREATE TABLE IF NOT EXISTS ${q}${table.name}${q} ('
	}

	if alternative {
		// sysobjects stores name and xtype as string literals, independent of the identifier quote q.
		name_literal := sql_string_literal(sql_dialect, table.name)!
		str = "IF NOT EXISTS (SELECT * FROM sysobjects WHERE name=${name_literal} and xtype='U') CREATE TABLE ${q}${table.name}${q} ("
	}

	mut fs := []string{}
	mut unique_fields := []string{}
	mut unique := map[string][]string{}
	mut primary := ''
	mut primary_typ := 0
	mut table_comment := ''
	mut field_comments := map[string]string{}
	mut index_fields := []string{}
	mut unique_key_fields := [][]string{}

	valid_sql_field_names := fields.map(sql_field_name(it))

	for attr in table.attrs {
		match attr.name {
			'comment' {
				if attr.arg != '' && attr.kind == .string {
					table_comment = attr.arg
				}
			}
			'index' {
				attr_fields := parse_table_attr_fields(table, attr, valid_sql_field_names) or {
					return err
				}
				for field_name in attr_fields {
					if field_name !in index_fields {
						index_fields << field_name
					}
				}
			}
			'unique_key' {
				attr_fields := parse_table_attr_fields(table, attr, valid_sql_field_names) or {
					return err
				}
				if attr_fields.len > 0 {
					unique_key_fields << attr_fields
				}
			}
			else {}
		}
	}

	for field in fields {
		if field.is_arr {
			continue
		}
		mut default_val := field.default_val
		mut has_default := default_val != ''
		mut default_is_literal := false
		mut nullable := field.nullable
		mut is_unique := false
		mut is_skip := false
		mut unique_len := 0
		mut references_table := ''
		mut references_field := ''
		mut field_comment := ''
		mut field_name := sql_field_name(field)
		mut col_typ := sql_from_v(sql_field_type(field)) or {
			// Struct fields are treated as foreign key references, which requires a primary key
			if primary_typ == 0 {
				return error("struct field `${field_name}` in table `${table.name}` requires a primary key field for foreign key reference - add a field with [primary] attribute or use [sql: '-'] to skip this field")
			}
			field_name = '${field_name}_id'
			sql_from_v(primary_typ)!
		}
		for attr in field.attrs {
			match attr.name {
				'sql' {
					// [sql:'-']
					if attr.arg == '-' {
						is_skip = true
					}
				}
				'primary' {
					primary = field_name
					primary_typ = field.typ
				}
				'unique' {
					if attr.arg != '' {
						if attr.kind == .string {
							if attr.arg !in unique {
								unique[attr.arg] = []string{}
							}
							unique[attr.arg] << field_name
							continue
						} else if attr.kind == .number {
							unique_len = attr.arg.int()
							is_unique = true
							continue
						}
					}
					is_unique = true
				}
				'skip' {
					is_skip = true
				}
				'sql_type' {
					col_typ = attr.arg.str()
				}
				'default' {
					has_default = true
					if default_val == '' {
						arg := attr.arg.trim_space()
						if arg.len >= 2 && arg.starts_with('`') && arg.ends_with('`') {
							// As documented, a value surrounded by backticks is a plain
							// string, that has to reach the DB as a quoted SQL literal,
							// instead of verbatim SQL like `CURRENT_TIME`.
							default_is_literal = true
							default_val = arg#[1..-1]
						} else {
							default_val = arg
						}
					}
				}
				'references' {
					nullable = true
					if attr.arg == '' {
						if field.name.ends_with('_id') {
							references_table = field.name.trim_string_right('_id')
							references_field = 'id'
						} else {
							return error("references attribute can only be implicit if the field name ends with '_id'")
						}
					} else {
						if attr.arg.trim(' ') == '' {
							return error("references attribute needs to be in the format [references], [references: 'tablename'], or [references: 'tablename(field_id)']")
						}
						ref_arg := trim_attr_arg(attr.arg)
						if ref_arg.contains('(') {
							if ref_table, ref_field := ref_arg.split_once('(') {
								if !ref_field.ends_with(')') {
									return error("explicit references attribute should be written as [references: 'tablename(field_id)']")
								}
								references_table = ref_table
								references_field = ref_field[..ref_field.len - 1]
							}
						} else {
							references_table = ref_arg
							references_field = 'id'
						}
					}
				}
				'comment' {
					if attr.arg != '' && attr.kind == .string {
						field_comment = attr.arg
						field_comments[field_name] = field_comment
					}
				}
				'index' {
					if field_name !in index_fields {
						index_fields << field_name
					}
				}
				else {}
			}
		}
		if is_skip {
			continue
		}
		mut stmt := ''
		if col_typ == '' {
			return error('Unknown type (${field.typ}) for field ${field.name} in struct ${table.name}')
		}
		stmt = '${q}${field_name}${q} ${col_typ}'
		if defaults && has_default {
			if default_is_literal {
				stmt += ' DEFAULT ${sql_string_literal(sql_dialect, default_val)!}'
			} else if default_val != '' {
				stmt += ' DEFAULT ${default_val}'
			} else {
				// Handle @[default: ''] - explicitly set DEFAULT '' for the column
				stmt += " DEFAULT ''"
			}
		}
		if sql_dialect == .mysql && field_comment != '' {
			stmt += ' COMMENT ${sql_comment_literal(field_comment)}'
		}
		if !nullable {
			stmt += ' NOT NULL'
		}
		if is_unique {
			mut f := 'UNIQUE(${q}${field_name}${q}'
			if col_typ == 'TEXT' && def_unique_len > 0 {
				if unique_len > 0 {
					f += '(${unique_len})'
				} else {
					f += '(${def_unique_len})'
				}
			}
			f += ')'
			unique_fields << f
		}
		if references_table != '' {
			stmt += ' REFERENCES ${q}${references_table}${q}(${q}${references_field}${q})'
		}
		fs << stmt
	}

	if unique.len > 0 {
		for k, v in unique {
			mut tmp := []string{}
			for f in v {
				tmp << '${q}${f}${q}'
			}
			// vsql does not support bracketed comments.
			if sql_dialect == .vsql {
				fs << 'UNIQUE(${tmp.join(', ')})'
			} else {
				fs << '/* ${k} */UNIQUE(${tmp.join(', ')})'
			}
		}
	}
	for key_fields in unique_key_fields {
		mut tmp := []string{}
		for field_name in key_fields {
			tmp << '${q}${field_name}${q}'
		}
		fs << 'UNIQUE(${tmp.join(', ')})'
	}

	if primary != '' {
		fs << 'PRIMARY KEY(${q}${primary}${q})'
	}

	fs << unique_fields
	unique_fields.clear() // ownership transferred to fs to avoid double-free under -autofree
	str += fs.join(', ')
	if index_fields.len > 0 && sql_dialect == .mysql {
		str += ', INDEX `idx_${table.name}` (`'
		str += index_fields.join('`,`')
		str += '`)'
	}
	str += ')'
	if sql_dialect == .mysql && table_comment != '' {
		str += ' COMMENT = ${sql_comment_literal(table_comment)}'
	}
	mut statements := [str + ';']

	if sql_dialect in [.pg, .h2] {
		quote := '"'
		if table_comment != '' {
			statements << 'COMMENT ON TABLE ${quote}${table.name}${quote} IS ${sql_comment_literal(table_comment)};'
		}
		for f, c in field_comments {
			statements << 'COMMENT ON COLUMN ${quote}${table.name}${quote}.${quote}${f}${quote} IS ${sql_comment_literal(c)};'
		}
	}
	if sql_dialect in [.pg, .sqlite, .h2] && index_fields.len > 0 {
		quote := '"'
		mut index := 'CREATE INDEX IF NOT EXISTS ${quote}idx_${table.name}${quote} ON ${quote}${table.name}${quote} (${quote}'
		index += index_fields.join('","')
		statements << index + '${quote});'
	}
	$if trace_orm_create ? {
		eprintln('> orm_create table: ${table.name} | query: ${statements.join('\n')}')
	}
	$if trace_orm ? {
		eprintln('> orm: ${statements.join('\n')}')
	}

	return statements
}

// Get's the sql field type
fn sql_field_type(field TableField) int {
	mut typ := field.typ
	for attr in field.attrs {
		// @[serial]
		if attr.name == 'serial' && attr.kind == .plain && !attr.has_arg {
			typ = serial
			break
		}

		if attr.kind == .plain && attr.name == 'sql' && attr.arg != '' {
			// @[sql: serial]
			if attr.arg.to_lower() == 'serial' {
				typ = serial
				break
			}
			typ = type_idx[attr.arg]
			break
		}
	}
	return typ
}

// Get's the sql field name
fn sql_field_name(field TableField) string {
	mut name := field.name
	for attr in field.attrs {
		if attr.name == 'sql' && attr.has_arg && attr.kind == .string {
			name = trim_attr_arg(attr.arg)
			break
		}
	}
	return name
}

// Get's the SQL select expression for a field.
fn sql_field_select_expr(field TableField) string {
	for attr in field.attrs {
		if attr.name == 'sql_select' && attr.has_arg {
			return trim_attr_arg(attr.arg)
		}
	}
	return sql_field_name(field)
}

// needed for backend functions

fn bool_to_primitive(b bool) Primitive {
	return Primitive(b)
}

fn option_bool_to_primitive(b ?bool) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_bool_to_primitive(b []bool) Primitive {
	return Primitive(b.map(bool_to_primitive(it)))
}

fn f32_to_primitive(b f32) Primitive {
	return Primitive(b)
}

fn option_f32_to_primitive(b ?f32) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_f32_to_primitive(b []f32) Primitive {
	return Primitive(b.map(f32_to_primitive(it)))
}

fn f64_to_primitive(b f64) Primitive {
	return Primitive(b)
}

fn option_f64_to_primitive(b ?f64) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_f64_to_primitive(b []f64) Primitive {
	return Primitive(b.map(f64_to_primitive(it)))
}

fn i8_to_primitive(b i8) Primitive {
	return Primitive(b)
}

fn option_i8_to_primitive(b ?i8) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_i8_to_primitive(b []i8) Primitive {
	return Primitive(b.map(i8_to_primitive(it)))
}

fn i16_to_primitive(b i16) Primitive {
	return Primitive(b)
}

fn option_i16_to_primitive(b ?i16) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_i16_to_primitive(b []i16) Primitive {
	return Primitive(b.map(i16_to_primitive(it)))
}

fn int_to_primitive(b int) Primitive {
	return Primitive(b)
}

fn option_int_to_primitive(b ?int) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_int_to_primitive(b []int) Primitive {
	return Primitive(b.map(int_to_primitive(it)))
}

// int_literal_to_primitive handles int literal value
fn int_literal_to_primitive(b int) Primitive {
	return Primitive(b)
}

fn option_int_literal_to_primitive(b ?int) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_int_literal_to_primitive(b []int) Primitive {
	return Primitive(b.map(int_literal_to_primitive(it)))
}

// float_literal_to_primitive handles float literal value
fn float_literal_to_primitive(b f64) Primitive {
	return Primitive(b)
}

fn option_float_literal_to_primitive(b ?f64) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_float_literal_to_primitive(b []f64) Primitive {
	return Primitive(b.map(float_literal_to_primitive(it)))
}

fn i64_to_primitive(b i64) Primitive {
	return Primitive(b)
}

fn option_i64_to_primitive(b ?i64) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_i64_to_primitive(b []i64) Primitive {
	return Primitive(b.map(i64_to_primitive(it)))
}

fn u8_to_primitive(b u8) Primitive {
	return Primitive(b)
}

fn option_u8_to_primitive(b ?u8) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_u8_to_primitive(b []u8) Primitive {
	return Primitive(b.map(u8_to_primitive(it)))
}

fn u16_to_primitive(b u16) Primitive {
	return Primitive(b)
}

fn option_u16_to_primitive(b ?u16) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_u16_to_primitive(b []u16) Primitive {
	return Primitive(b.map(u16_to_primitive(it)))
}

fn u32_to_primitive(b u32) Primitive {
	return Primitive(b)
}

fn option_u32_to_primitive(b ?u32) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_u32_to_primitive(b []u32) Primitive {
	return Primitive(b.map(u32_to_primitive(it)))
}

fn u64_to_primitive(b u64) Primitive {
	return Primitive(b)
}

fn option_u64_to_primitive(b ?u64) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_u64_to_primitive(b []u64) Primitive {
	return Primitive(b.map(u64_to_primitive(it)))
}

fn string_to_primitive(b string) Primitive {
	return Primitive(b)
}

fn option_string_to_primitive(b ?string) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_string_to_primitive(b []string) Primitive {
	return Primitive(b.map(string_to_primitive(it)))
}

fn time_to_primitive(b time.Time) Primitive {
	return Primitive(b)
}

fn option_time_to_primitive(b ?time.Time) Primitive {
	return if b_ := b { Primitive(b_) } else { null_primitive }
}

fn array_time_to_primitive(b []time.Time) Primitive {
	return Primitive(b.map(time_to_primitive(it)))
}

fn infix_to_primitive(b InfixType) Primitive {
	return Primitive(b)
}

fn factory_insert_qm_value(num bool, qm string, c int) string {
	if num {
		return '${qm}${c}'
	} else {
		return '${qm}'
	}
}
