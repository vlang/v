module orm

import time
import strconv
import strings.textscanner

const operators = ['=', '!=', '<>', '>=', '<=', '>', '<', 'LIKE', 'ILIKE', 'IS NULL', 'IS NOT NULL',
	'IN', 'NOT IN']!

pub struct AggregateValue {
pub:
	has_value bool
	value     Primitive = Null{}
}

enum RelationLoadMode {
	explicit
	implicit
}

@[heap]
pub struct QueryBuilder[T] {
mut:
	relation_load_mode RelationLoadMode
	include_paths      [][]string
	last_include_path  []string
	hydration_fields   []string
	builder_error      string
pub mut:
	meta                  []TableField
	valid_sql_field_names []string
	conn                  Connection
	config                SelectConfig
	data                  QueryData
	where                 QueryData
	plan                  ?&SqlQuery
}

// v_sql_plan installs a full SQL plan. When set, query execution goes through
// PlanConnection instead of the legacy SelectConfig/QueryData path.
fn (qb_ &QueryBuilder[T]) v_sql_plan(p &SqlQuery) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.plan = p
	return qb
}

// select_rows runs the current query, preferring the full-SQL plan path when a
// plan is installed and the connection supports it.
fn (qb_ &QueryBuilder[T]) select_rows() ![][]Primitive {
	qb := unsafe { qb_ }
	if plan := qb.plan {
		if qb.conn is PlanConnection {
			mut pc := qb.conn as PlanConnection
			return pc.select_plan(qb.config, plan)
		}
		return error('orm: full-SQL plan requires a PlanConnection (connection does not support select_plan)')
	}
	return qb.conn.select(qb.config, qb.data, qb.where)
}

// include loads a direct relationship when query runs. Unrequested relationships remain unloaded.
pub fn (qb_ &QueryBuilder[T]) include(field string) !&QueryBuilder[T] {
	if field.trim_space().len == 0 || field.contains('.') {
		return error('include: expected a direct relationship name')
	}
	path := canonical_include_path[T]([field])!
	mut qb := unsafe { qb_ }
	qb.add_include_path(path)
	qb.last_include_path = path
	return qb
}

// then_include continues the last included path. query and reset clear that path.
pub fn (qb_ &QueryBuilder[T]) then_include(field string) !&QueryBuilder[T] {
	if qb_.last_include_path.len == 0 {
		return error('then_include: call `include` before `then_include`')
	}
	if field.trim_space().len == 0 || field.contains('.') {
		return error('then_include: expected a direct relationship name')
	}
	mut candidate := qb_.last_include_path.clone()
	candidate << field
	path := canonical_include_path[T](candidate)!
	mut qb := unsafe { qb_ }
	qb.add_include_path(path)
	qb.last_include_path = path
	return qb
}

fn (qb_ &QueryBuilder[T]) add_include_path(path []string) {
	mut qb := unsafe { qb_ }
	for existing in qb.include_paths {
		if existing == path {
			return
		}
	}
	qb.include_paths << path
}

// new_query creates a query for struct `T` with explicit relationship loading.
// Use include and then_include to request related data.
@[deprecated: 'the Function Call API (orm_fn) will be moved out of the standard library after 2027-08-17; see https://github.com/vlang/v/issues/27001']
@[deprecated_after: '2027-02-18']
pub fn new_query[T](conn Connection) &QueryBuilder[T] {
	return new_query_internal[T](conn)
}

fn new_query_internal[T](conn Connection) &QueryBuilder[T] {
	meta := struct_meta[T]()
	return &QueryBuilder[T]{
		meta:                  meta
		valid_sql_field_names: meta.map(sql_field_name(it))
		conn:                  conn
		config:                SelectConfig{
			table: table_from_struct[T](meta)
		}
		data:                  QueryData{}
		where:                 QueryData{}
	}
}

// reset reset a query object, but keep the connection and table name
pub fn (qb_ &QueryBuilder[T]) reset() &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	old_table := qb.config.table
	qb.config = SelectConfig{
		table: old_table
	}
	qb.data = QueryData{}
	qb.where = QueryData{}
	qb.builder_error = ''
	qb.relation_load_mode = .explicit
	qb.include_paths = [][]string{}
	qb.last_include_path = []string{}
	qb.hydration_fields = []string{}
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_select_fields(fields []string) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.relation_load_mode = .implicit
	qb.config.fields = fields.map(qb.v_sql_field_name(it))
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_select_qualified_fields(fields []string) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.relation_load_mode = .implicit
	mut select_fields := fields.map(qb.v_sql_field_name(it))
	if select_fields.len == 0 {
		for field in qb.meta {
			if !field.is_arr {
				select_fields << sql_field_name(field)
			}
		}
	}
	qb.config.fields = select_fields
	qb.config.select_exprs = select_fields.map(qb.v_sql_qualified_select_expr(it))
	return qb
}

// ensure_preloads joins to-one relationships of an implicit select into the
// main query, so each level costs no extra query.
fn (qb_ &QueryBuilder[T]) ensure_preloads() ! {
	if qb_.relation_load_mode != .implicit || qb_.config.has_distinct
		|| qb_.config.aggregate_kind != .none || qb_.plan != none || tenant_filter_state.enabled {
		// Plans define their own projection. Tenant filters apply to each batched query.
		return
	}
	mut qb := unsafe { qb_ }
	empty := $zero(T)
	$for field in T.fields {
		$if field.typ is $option {
		} $else $if field.unaliased_typ is $struct {
			if !field.is_array && !field.is_embed && !orm_type_name_is_time(typeof(field).name) {
				lookup := orm_field_sql_name(field.attrs, field.name)
				// A skipped field has no column, so there is nothing to join with.
				if !orm_field_is_skipped(field.attrs)
					&& (qb.config.fields.len == 0 || lookup in qb.config.fields) {
					qb.v_sql_preload(field.name, lookup, empty.$(field.name))!
				}
			}
		}
	}
}

// v_sql_preload registers a to-one relationship of `U` to be loaded through a
// LEFT JOIN in this query.
fn (qb_ &QueryBuilder[T]) v_sql_preload[U](field string, lookup_col string, _ U) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	meta := struct_meta[U]()
	table := table_from_struct[U](meta)
	if table.name == qb.config.table.name
		|| qb.config.preloads.any(it.field == field || it.table.name == table.name) {
		return qb
	}
	if qb.config.joins.any(it.table.name == table.name) {
		return qb
	}
	primary := find_save_primary_field_name(meta) or {
		return error('preload: table `${table.name}` requires a `@[primary]` or `id` field')
	}
	mut fields := []string{}
	mut types := []int{}
	for f in meta {
		if f.is_arr {
			continue
		}
		fields << sql_field_name(f)
		types << f.typ
	}
	qb.config.preloads << PreloadConfig{
		field:       field
		table:       table
		lookup_col:  lookup_col
		primary_col: primary
		fields:      fields
		types:       types
	}
	return qb
}

fn (qb &QueryBuilder[T]) v_sql_qualified_select_expr(field string) string {
	for meta_field in qb.meta {
		if sql_field_name(meta_field) == field {
			select_expr := sql_field_select_expr(meta_field)
			if select_expr != field {
				return select_expr
			}
			break
		}
	}
	return table_qualified_field(qb.config.table.name, field)
}

fn (qb_ &QueryBuilder[T]) v_sql_where_primitive(field string, kind OperationKind, value Primitive) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	normalized := if kind in [.in, .not_in]! { normalize_primitive_argument(value) } else { value }
	qb.where.fields << qb.v_sql_field_name(field)
	qb.where.data << normalized
	qb.where.types << primitive_type(normalized)
	qb.where.kinds << kind
	qb.config.has_where = true
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_where_condition(condition string, params []Primitive) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.append_conditions(condition, params, true) or {
		qb.builder_error = err.msg()
		return qb
	}
	qb.config.has_where = true
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_qualified_where_condition(condition string, params []Primitive) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	start := qb.where.fields.len
	qb.append_conditions(condition, params, true) or {
		qb.builder_error = err.msg()
		return qb
	}
	for i in start .. qb.where.fields.len {
		qb.where.fields[i] = table_qualified_field(qb.config.table.name, qb.where.fields[i])
	}
	qb.config.has_where = true
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_error(message string) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.builder_error = message
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_where_query_data(data QueryData) &QueryBuilder[T] {
	mapped := qb_.v_sql_mapped_query_data(data)
	return qb_.v_sql_where_mapped_query_data(mapped)
}

fn (qb_ &QueryBuilder[T]) v_sql_qualified_where_query_data(data QueryData) &QueryBuilder[T] {
	mut mapped := qb_.v_sql_mapped_query_data(data)
	for i in 0 .. mapped.fields.len {
		mapped.fields[i] = table_qualified_field(qb_.config.table.name, mapped.fields[i])
	}
	return qb_.v_sql_where_mapped_query_data(mapped)
}

fn (qb_ &QueryBuilder[T]) v_sql_where_mapped_query_data(mapped QueryData) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	if mapped.fields.len == 0 {
		if qb.data.fields.len > 0 && qb.where.fields.len == 0 && qb.builder_error.len == 0 {
			qb.builder_error = '${@FN}(): dynamic SQL UPDATE requires a WHERE clause'
		}
		return qb
	}
	if qb.where.fields.len > 0 {
		qb.where.is_and << true
	}
	offset := qb.where.fields.len
	qb.where.fields << mapped.fields
	for item in mapped.data {
		qb.where.data << item
	}
	qb.where.types << mapped.types
	qb.where.kinds << mapped.kinds
	for item in mapped.parentheses {
		if item.len == 2 {
			qb.where.parentheses << [item[0] + offset, item[1] + offset]
		}
	}
	qb.where.auto_fields << mapped.auto_fields
	qb.where.is_and << mapped.is_and
	qb.config.has_where = true
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_set_primitive(field string, value Primitive) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.data.fields << qb.v_sql_field_name(field)
	qb.data.data << value
	qb.data.types << primitive_type(value)
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_set_query_data(data QueryData) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	mapped := qb.v_sql_mapped_query_data(data)
	if mapped.fields.len == 0 {
		if qb.data.fields.len == 0 && qb.builder_error.len == 0 {
			qb.builder_error = '${@FN}(): dynamic SQL UPDATE requires at least one assignment'
		}
		return qb
	}
	qb.data.fields << mapped.fields
	for item in mapped.data {
		qb.data.data << item
	}
	qb.data.types << mapped.types
	qb.data.kinds << mapped.kinds
	qb.data.parentheses << mapped.parentheses
	qb.data.auto_fields << mapped.auto_fields
	qb.data.is_and << mapped.is_and
	return qb
}

fn (qb &QueryBuilder[T]) v_sql_mapped_query_data(data QueryData) QueryData {
	mut mapped := clone_query_data(data)
	mapped.fields = []string{cap: data.fields.len}
	for field in data.fields {
		mapped.fields << qb.v_sql_field_name(field)
	}
	return mapped
}

fn v_sql_query_data_add(data QueryData, field string, kind OperationKind, value Primitive, is_and bool) QueryData {
	mut out := clone_query_data(data)
	if out.fields.len > 0 {
		out.is_and << is_and
	}
	out.fields << field
	out.kinds << kind
	if !kind.is_unary() {
		normalized := if kind in [.in, .not_in]! {
			normalize_primitive_argument(value)
		} else {
			value
		}
		out.data << normalized
		out.types << primitive_type(normalized)
	}
	return out
}

fn v_sql_query_data_parentheses(data QueryData, start int) QueryData {
	mut out := clone_query_data(data)
	if out.fields.len > start {
		out.parentheses << [start, out.fields.len - 1]
	}
	return out
}

fn (qb_ &QueryBuilder[T]) v_sql_order(field string, desc bool) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.config.has_order = true
	qb.config.order = qb.v_sql_field_name(field)
	qb.config.order_type = if desc { OrderType.desc } else { OrderType.asc }
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_qualified_order(field string, desc bool) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.config.has_order = true
	qb.config.order = table_qualified_field(qb.config.table.name, qb.v_sql_field_name(field))
	qb.config.order_type = if desc { OrderType.desc } else { OrderType.asc }
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_join(kind JoinType, table Table, left_col string, right_col string) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.config.joins << JoinConfig{
		kind:          kind
		table:         table
		on_left_table: qb.config.table.name
		on_left_col:   qb.v_sql_field_name(left_col)
		on_right_col:  orm_table_sql_field_name(table, right_col)
	}
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_join_from(kind JoinType, left_table Table, table Table, left_col string, right_col string) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.config.joins << JoinConfig{
		kind:          kind
		table:         table
		on_left_table: left_table.name
		on_left_col:   orm_table_sql_field_name(left_table, left_col)
		on_right_col:  orm_table_sql_field_name(table, right_col)
	}
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_distinct() &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.config.has_distinct = true
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_limit(limit int) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	if limit >= 0 {
		// LIMIT precedes OFFSET in the binding list regardless of call order.
		end := qb.data.data.len - int(qb.config.has_offset)
		if qb.config.has_limit {
			qb.data.data[end - 1] = Primitive(limit)
		} else {
			qb.data.data.insert(end, Primitive(limit))
			qb.data.types << type_idx['int']
			qb.config.has_limit = true
		}
	} else {
		qb.builder_error = '${@FN}(): `limit` should be a non-negative integer'
	}
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_offset(offset int) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	if offset >= 0 {
		if qb.config.has_offset {
			qb.data.data[qb.data.data.len - 1] = Primitive(offset)
		} else {
			qb.data.data << Primitive(offset)
			qb.data.types << type_idx['int']
			qb.config.has_offset = true
		}
	} else {
		qb.builder_error = '${@FN}(): `offset` should be a non-negative integer'
	}
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_update_and_zero() !int {
	mut qb := unsafe { qb_ }
	qb.update()!
	return 0
}

fn (qb_ &QueryBuilder[T]) v_sql_delete_and_zero() !int {
	mut qb := unsafe { qb_ }
	qb.delete()!
	return 0
}

fn (qb_ &QueryBuilder[T]) v_sql_update_many_and_zero(values []T, key_field string, field_names []string) !int {
	mut qb := unsafe { qb_ }
	mut conn := qb.conn
	update_many[T](mut conn, values, qb.v_sql_field_name(key_field),
		...field_names.map(qb.v_sql_field_name(it)))!
	return 0
}

fn (qb &QueryBuilder[T]) v_sql_field_name(field string) string {
	return meta_sql_field_name(qb.meta, field)
}

fn meta_sql_field_name(meta []TableField, field string) string {
	for meta_field in meta {
		if meta_field.name == field || sql_field_name(meta_field) == field {
			return sql_field_name(meta_field)
		}
		if meta_field.name.ends_with('.${field}') {
			return sql_field_name(meta_field)
		}
	}
	return field
}

fn orm_table_sql_field_name(table Table, field string) string {
	for i, name in table.fields {
		if name == field || (i < table.columns.len && table.columns[i] == field) {
			if i < table.columns.len && table.columns[i].len > 0 {
				return table.columns[i]
			}
			return name
		}
	}
	return field
}

fn (qb_ &QueryBuilder[T]) v_sql_table_attrs(attrs []VAttribute) &QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.config.table.attrs = attrs
	for attr in attrs {
		if attr_name_matches(attr.name, 'table') && attr.has_arg {
			qb.config.table.name = trim_attr_arg(attr.arg)
			break
		}
	}
	return qb
}

// SQL gives AND higher precedence than OR. Group an operand only if an OR
// between its fields is not already enclosed by parentheses.
fn group_where_disjunction(mut where QueryData, first int, last int) {
	for i in first .. last {
		if !where.is_and[i] && !where.parentheses.any(it[0] <= i && i < it[1]) {
			where.parentheses << [first, last]
			return
		}
	}
}

// where combines the previous filter and the supplied condition with `AND`.
// valid token in the `condition` include: `field's names`, `operator`, `(`, `)`, `?`, `AND`, `OR`, `||`, `&&`,
// valid `operator` incldue: `=`, `!=`, `<>`, `>=`, `<=`, `>`, `<`, `LIKE`, `ILIKE`, `IS NULL`, `IS NOT NULL`, `IN`, `NOT IN`
// example: `where('(a > ? AND b <= ?) OR (c <> ? AND (x = ? OR y = ?))', a, b, c, x, y)`
pub fn (qb_ &QueryBuilder[T]) where(condition string, params ...Primitive) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	offset := qb.where.fields.len
	qb.append_conditions(condition, params, true)!
	if offset > 0 && qb.where.fields.len > offset {
		group_where_disjunction(mut qb.where, 0, offset - 1)
		group_where_disjunction(mut qb.where, offset, qb.where.fields.len - 1)
	}
	qb.config.has_where = true
	return qb
}

// or_where create a `where` clause, it will `OR` with previous `where` clause.
pub fn (qb_ &QueryBuilder[T]) or_where(condition string, params ...Primitive) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.append_conditions(condition, params, false)!
	qb.config.has_where = true
	return qb
}

fn normalize_primitive_arguments(params []Primitive) []Primitive {
	mut normalized := []Primitive{cap: params.len}
	for i := 0; i < params.len; i++ {
		normalized << normalize_primitive_argument(params[i])
	}
	return normalized
}

fn normalize_primitive_argument(value Primitive) Primitive {
	return match value {
		[]Primitive {
			value
		}
		[]bool {
			Primitive(value.map(bool_to_primitive(it)))
		}
		[]f32 {
			Primitive(value.map(f32_to_primitive(it)))
		}
		[]f64 {
			Primitive(value.map(f64_to_primitive(it)))
		}
		[]i8 {
			Primitive(value.map(i8_to_primitive(it)))
		}
		[]i16 {
			Primitive(value.map(i16_to_primitive(it)))
		}
		[]int {
			Primitive(value.map(int_to_primitive(it)))
		}
		[]i64 {
			Primitive(value.map(i64_to_primitive(it)))
		}
		[]u8 {
			Primitive(value.map(u8_to_primitive(it)))
		}
		[]u16 {
			Primitive(value.map(u16_to_primitive(it)))
		}
		[]u32 {
			Primitive(value.map(u32_to_primitive(it)))
		}
		[]u64 {
			Primitive(value.map(u64_to_primitive(it)))
		}
		[]string {
			Primitive(value.map(string_to_primitive(it)))
		}
		[]time.Time {
			Primitive(value.map(time_to_primitive(it)))
		}
		[]InfixType {
			Primitive(value.map(infix_to_primitive(it)))
		}
		else {
			value
		}
	}
}

fn parse_error(msg string, pos int, conds string) ! {
	mut m := msg + '\n' + '\t' + conds + '\n\t' + ' '.repeat(pos) + '^\n'
	return error(m)
}

enum ParserState {
	field
	op
	qm
	complete
}

struct MyTextScanner {
	textscanner.TextScanner
mut:
	last_tok_start int
}

// next_tok get next token from scanner, skip whitespace
fn (mut ss MyTextScanner) next_tok() string {
	mut ret := ''
	ss.skip_whitespace()
	ss.last_tok_start = ss.pos
	ss_upper := ss.input.to_upper()

	// check for longest token first
	if ss_upper[ss.pos..].starts_with('IS NOT NULL') {
		ss.pos += 11
		return 'IS NOT NULL'
	}
	if ss_upper[ss.pos..].starts_with('IS NULL') {
		ss.pos += 7
		return 'IS NULL'
	}
	if ss_upper[ss.pos..].starts_with('NOT IN') {
		ss.pos += 6
		return 'NOT IN'
	}
	if ss.remaining() >= 2 {
		two_chars := ss.input[ss.pos..ss.pos + 2]
		if two_chars in ['>=', '<=', '<>', '!=', '||', '&&'] {
			ss.pos += 2
			return two_chars
		}
	}
	if ss.remaining() > 0 {
		c := ss.input[ss.pos]
		if c in [`>`, `<`, `=`] {
			ss.pos++
			return c.ascii_str()
		}
	}
	for ss.remaining() > 0 {
		c := u8(ss.next()) // only support ascii now
		if c.is_alnum() || c == `_` || c == `$` || c == `.` {
			ret += c.ascii_str()
		} else {
			if ret.len == 0 {
				ret = c.ascii_str()
			} else {
				// already contain a tok
				ss.back()
			}
			break
		}
	}
	return ret
}

// The parser only appends. Roll back a failed clause and its leading connector.
fn (mut qb QueryBuilder[T]) append_conditions(condition string, params []Primitive, is_and bool) ! {
	fields := qb.where.fields.len
	data := qb.where.data.len
	kinds := qb.where.kinds.len
	connectors := qb.where.is_and.len
	groups := qb.where.parentheses.len
	if fields > 0 {
		qb.where.is_and << is_and
	}
	qb.parse_conditions(condition, normalize_primitive_arguments(params)) or {
		qb.where.fields.trim(fields)
		qb.where.data.trim(data)
		qb.where.kinds.trim(kinds)
		qb.where.is_and.trim(connectors)
		qb.where.parentheses.trim(groups)
		return err
	}
}

// parse_conditions update `qb` by parsing the `conds` string
fn (qb_ &QueryBuilder[T]) parse_conditions(conds string, params []Primitive) ! {
	mut qb := unsafe { qb_ }
	parse_query_conditions(conds, params, qb.meta, qb.valid_sql_field_names, qb.config.table,
		@FN, mut qb.where)!
}

// The condition grammar depends on runtime metadata, not the model type. Keep one
// parser body shared by all QueryBuilder specializations (issue #31282).
fn parse_query_conditions(conds string, params []Primitive, meta []TableField, valid_sql_field_names []string, table Table, caller string, mut where QueryData) ! {
	// conditions: '(a > ? AND b <= ?) OR (c <> ? AND (x = ? OR y = ?))'
	if conds.len == 0 {
		return error('${caller}(): empty condition')
	}
	required_params := conds.count('?')
	if required_params != params.len {
		parse_error('${caller}(): condition requires `${required_params}` params but got `${params.len}`',
			0, conds)!
	}

	mut s := MyTextScanner{
		input: conds
		ilen:  conds.len
	}

	mut state := ParserState.field
	mut tok := ''
	mut current_field := ''
	mut current_op := OperationKind.eq
	mut current_is_and := true
	mut i := 0
	mut paren_stack := []int{}
	mut is_first_field := true
	for s.remaining() > 0 {
		tok = s.next_tok()
		if tok == '' {
			break
		}
		match state {
			.field {
				// only support valid field names
				mapped_field := meta_sql_field_name(meta, tok)
				if mapped_field in valid_sql_field_names {
					current_field = mapped_field
					state = .op
				} else if tok == '(' {
					paren_stack << where.fields.len
				} else if tok == ')' {
					parse_error('${caller}: unexpected `)`', s.last_tok_start, conds)!
				} else {
					parse_error("${caller}: table `${table}` has no field's name: `${tok}`",
						s.last_tok_start, conds)!
				}
			}
			.op {
				current_op = match tok.to_upper() {
					'=' {
						OperationKind.eq
					}
					'<>' {
						OperationKind.neq
					}
					'!=' {
						OperationKind.neq
					}
					'>' {
						OperationKind.gt
					}
					'<' {
						OperationKind.lt
					}
					'>=' {
						OperationKind.ge
					}
					'<=' {
						OperationKind.le
					}
					'LIKE' {
						OperationKind.orm_like
					}
					'ILIKE' {
						OperationKind.orm_ilike
					}
					'IS NULL' {
						OperationKind.is_null
					}
					'IS NOT NULL' {
						OperationKind.is_not_null
					}
					'IN' {
						OperationKind.in
					}
					'NOT IN' {
						OperationKind.not_in
					}
					else {
						parse_error('${caller}(): unsupported operator: `${tok}`', s.last_tok_start,
							conds)!
						OperationKind.eq
					}
				}

				state = if current_op in [.is_null, .is_not_null] { .complete } else { .qm }
			}
			.qm {
				if tok != '?' {
					parse_error('${caller}(): expected `?`', s.last_tok_start, conds)!
				}
				where.data << params[i]
				i++
				state = .complete
			}
			.complete {
				if tok == ')' {
					if paren_stack.len == 0 {
						parse_error('${caller}: unexpected `)`', s.last_tok_start, conds)!
					}
					start_pos := paren_stack.pop()
					where.parentheses << [start_pos, where.fields.len - 1]
				} else if tok == 'AND' {
					current_is_and = true
					state = .field
				} else if tok == 'OR' {
					current_is_and = false
					state = .field
				} else if tok == '&&' {
					current_is_and = true
					state = .field
				} else if tok == '||' {
					current_is_and = false
					state = .field
				} else {
					parse_error('${caller}(): unexpected `${tok}`, maybe `AND`,`OR`',
						s.last_tok_start, conds)!
				}
				continue
			}
		}
		if state == .complete {
			where.fields << current_field
			where.kinds << current_op
			if !is_first_field {
				where.is_and << current_is_and
			}
			is_first_field = false
		}
	}
	if paren_stack.len > 0 {
		parse_error('${caller}(): missing `)`', conds.len, conds)!
	}
	if state != .complete {
		parse_error('${caller}(): incomplete condition', conds.len, conds)!
	}
}

// order create a `order` clause
pub fn (qb_ &QueryBuilder[T]) order(order_type OrderType, field string) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	if field in qb.valid_sql_field_names {
		qb.config.has_order = true
		qb.config.order = field
		qb.config.order_type = order_type
	} else {
		return error("${@FN}(): table `${qb.config.table}` has no field's name: `${field}`")
	}
	return qb
}

// limit sets or replaces the maximum number of rows to return.
pub fn (qb_ &QueryBuilder[T]) limit(limit int) !&QueryBuilder[T] {
	if limit <= 0 {
		return error('${@FN}(): `limit` should be a positive integer')
	}
	return qb_.v_sql_limit(limit)
}

// offset sets or replaces the number of rows to skip.
pub fn (qb_ &QueryBuilder[T]) offset(offset int) !&QueryBuilder[T] {
	if offset < 0 {
		return error('${@FN}(): `offset` should be a integer > 0')
	}
	return qb_.v_sql_offset(offset)
}

// select create a `select` clause
pub fn (qb_ &QueryBuilder[T]) select(fields ...string) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	for f in fields {
		if f !in qb.valid_sql_field_names {
			return error("${@FN}(): table `${qb.config.table}` has no field's name: `${f}`")
		}
	}
	qb.config.fields = fields
	return qb
}

// distinct marks the query as `SELECT DISTINCT`.
pub fn (qb_ &QueryBuilder[T]) distinct() !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	qb.config.has_distinct = true
	return qb
}

// set create a `set` clause for `update`
pub fn (qb_ &QueryBuilder[T]) set(assign string, values ...Primitive) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	if assign.len == 0 {
		return error('${@FN}(): empty `set`')
	}
	required_params := assign.count('?')
	if required_params != values.len {
		return error('${@FN}(): `set` requires `${required_params}` params but got `${values.len}`')
	}
	mut fields := []string{}
	assign_splits := assign.split_any(',')
	for assign_split in assign_splits {
		f := assign_split.split_any('=')
		if f.len != 2 {
			return error('${@FN}(): `set` syntax error, it should look like : `a=?,b=?`')
		}
		if f[1].trim_space() != '?' {
			return error('${@FN}(): `set` syntax error, it should look like : `a=?,b=?`')
		}
		field := f[0].trim_space()
		if field !in qb.valid_sql_field_names {
			return error("${@FN}(): table `${qb.config.table}` has no field's name: `${field}`")
		}
		fields << field
	}
	qb.data.fields << fields
	for v in values {
		qb.data.data << v
	}
	return qb
}

// table_from_struct get table from struct
fn table_from_struct[T](meta []TableField) Table {
	mut attrs := []VAttribute{}
	$for a in T.attributes {
		attrs << a
	}
	return table_from_struct_meta(T.name, meta, attrs)
}

// table_from_struct_meta does the runtime part of table resolution once for all models.
fn table_from_struct_meta(type_name string, meta []TableField, attrs []VAttribute) Table {
	mut table_name := type_name
	// Strip generic parameters from type name (e.g., Message[Payload] -> Message)
	if bracket_pos := table_name.index('[') {
		table_name = table_name[..bracket_pos]
	}
	mut has_custom_table_name := false
	for attr in attrs {
		if attr_name_matches(attr.name, 'table') && attr.has_arg {
			table_name = trim_attr_arg(attr.arg)
			has_custom_table_name = true
			break
		}
	}
	if !has_custom_table_name {
		// Strip the module prefix, e.g. `models.SendSMSRequest` -> `SendSMSRequest`, so the table
		// name matches the one the compiler generates for `sql db { create table ... }` (which uses
		// util.strip_mod_name). Otherwise inserts/selects would target `models.sendsmsrequest`, while
		// the table was created as `sendsmsrequest` (see vlang/v#28106, vlang/v#28107).
		table_name = table_name.all_after_last('.')
		// Keep default ORM table names aligned with unquoted SQL identifiers across DB drivers.
		table_name = table_name.to_lower()
	}
	return Table{
		name:    table_name
		attrs:   attrs
		fields:  meta.map(it.name)
		columns: meta.map(sql_field_name(it))
	}
}

fn orm_field_attrs_from_strings(field_attrs []string) ([]VAttribute, bool) {
	mut attrs := []VAttribute{}
	mut is_skip := false
	for attr in field_attrs {
		name, arg_text, has_arg := orm_attr_name_arg(attr)
		if !has_arg {
			ff := name
			if ff == 'skip' {
				is_skip = true
			}
			attrs << VAttribute{
				name: ff
			}
			continue
		}
		if has_arg {
			ff := arg_text
			if name == 'sql' && trim_attr_arg(ff) == '-' {
				is_skip = true
			}
			mut kind := AttributeKind.plain
			mut arg := ff
			if ff == 'true' || ff == 'false' {
				kind = .bool
			} else if ff.starts_with('if ') {
				kind = .comptime_define
			} else if (ff.starts_with("'") && ff.ends_with("'"))
				|| (ff.starts_with('"') && ff.ends_with('"')) {
				kind = .string
				arg = trim_attr_arg(ff)
			} else if ff.contains_only('0123456789') {
				kind = .number
			} else if ff !in ['serial', 'i8', 'i16', 'int', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32',
				'f64', 'bool', 'string'] {
				// @[sql: data_type] need kind = .plain
				// @[sql: column_name] need kind = .string
				kind = .string
			}
			attrs << VAttribute{
				name:    name
				has_arg: true
				arg:     arg
				kind:    kind
			}
		}
	}
	return attrs, is_skip
}

fn orm_attr_name_arg(attr string) (string, string, bool) {
	idx := attr.index(':') or { return attr.trim_space(), '', false }
	return attr[..idx].trim_space(), attr[idx + 1..].trim_space(), true
}

// Shared type classification keeps each model field specialization small.
fn orm_metadata_field_type(raw_type int, unaliased_type string, raw_name string, is_struct bool, is_enum bool) int {
	core := unaliased_type.trim_left('?')
	if typ := type_idx[core] {
		return typ
	}
	if core == 'time.Time' || raw_name.contains('time.Time') {
		return time_
	}
	if is_enum {
		return enum_
	}
	if is_struct {
		return type_idx['int']
	}
	return raw_type
}

fn orm_append_metadata_field(mut meta []TableField, name string, raw_type int, unaliased_type string, raw_name string, is_struct bool, is_enum bool, nullable bool, is_array bool, field_attrs []string) {
	attrs, is_skip := orm_field_attrs_from_strings(field_attrs)
	if is_skip {
		return
	}
	meta << TableField{
		name:     name
		typ:      orm_metadata_field_type(raw_type, unaliased_type, raw_name, is_struct, is_enum)
		nullable: nullable
		attrs:    attrs
		is_arr:   is_array || orm_type_name_is_optional_array(raw_name)
	}
}

// struct_meta return a struct's fields info
fn struct_meta[T]() []TableField {
	mut meta := []TableField{}
	$for field in T.fields {
		$if field.is_embed {
			$for sub in field.typ.fields {
				mut is_arr := false
				$if sub.unaliased_typ is $array {
					is_arr = true
				}
				orm_append_metadata_field(mut meta, '${field.name}.${sub.name}', sub.typ,
					typeof(sub).unaliased_typ, typeof(sub).name, sub.is_struct, sub.is_enum,
					sub.is_option, is_arr, sub.attrs)
			}
		} $else {
			mut is_arr := false
			$if field.unaliased_typ is $array {
				is_arr = true
			}
			orm_append_metadata_field(mut meta, field.name, field.typ,
				typeof(field).unaliased_typ, typeof(field).name, field.is_struct, field.is_enum,
				field.is_option, is_arr, field.attrs)
		}
	}
	return meta
}

// Keep primitive conversion outside the model field loop: every model shares these helpers.
fn row_primitive_to_i8(value Primitive) i8 {
	return match value {
		i8 { i8(value) }
		i16 { i8(value) }
		int { i8(value) }
		i64 { i8(value) }
		u8 { i8(value) }
		u16 { i8(value) }
		u32 { i8(value) }
		u64 { i8(value) }
		bool { i8(value) }
		f32 { i8(value) }
		f64 { i8(value) }
		else { 0 }
	}
}

fn row_primitive_to_i16(value Primitive) i16 {
	return match value {
		i8 { i16(value) }
		i16 { i16(value) }
		int { i16(value) }
		i64 { i16(value) }
		u8 { i16(value) }
		u16 { i16(value) }
		u32 { i16(value) }
		u64 { i16(value) }
		bool { i16(value) }
		f32 { i16(value) }
		f64 { i16(value) }
		else { 0 }
	}
}

fn row_primitive_to_int(value Primitive) int {
	return match value {
		i8 { int(value) }
		i16 { int(value) }
		int { int(value) }
		i64 { int(value) }
		u8 { int(value) }
		u16 { int(value) }
		u32 { int(value) }
		u64 { int(value) }
		bool { int(value) }
		f32 { int(value) }
		f64 { int(value) }
		else { 0 }
	}
}

fn row_primitive_to_i64(value Primitive) i64 {
	return match value {
		i8 { i64(value) }
		i16 { i64(value) }
		int { i64(value) }
		i64 { i64(value) }
		u8 { i64(value) }
		u16 { i64(value) }
		u32 { i64(value) }
		u64 { i64(value) }
		bool { i64(value) }
		f32 { i64(value) }
		f64 { i64(value) }
		else { 0 }
	}
}

fn row_primitive_to_u8(value Primitive) u8 {
	return match value {
		i8 { u8(value) }
		i16 { u8(value) }
		int { u8(value) }
		i64 { u8(value) }
		u8 { u8(value) }
		u16 { u8(value) }
		u32 { u8(value) }
		u64 { u8(value) }
		bool { u8(value) }
		f32 { u8(value) }
		f64 { u8(value) }
		else { 0 }
	}
}

fn row_primitive_to_u16(value Primitive) u16 {
	return match value {
		i8 { u16(value) }
		i16 { u16(value) }
		int { u16(value) }
		i64 { u16(value) }
		u8 { u16(value) }
		u16 { u16(value) }
		u32 { u16(value) }
		u64 { u16(value) }
		bool { u16(value) }
		f32 { u16(value) }
		f64 { u16(value) }
		else { 0 }
	}
}

fn row_primitive_to_u32(value Primitive) u32 {
	return match value {
		i8 { u32(value) }
		i16 { u32(value) }
		int { u32(value) }
		i64 { u32(value) }
		u8 { u32(value) }
		u16 { u32(value) }
		u32 { u32(value) }
		u64 { u32(value) }
		bool { u32(value) }
		f32 { u32(value) }
		f64 { u32(value) }
		else { 0 }
	}
}

fn row_primitive_to_u64(value Primitive) u64 {
	return match value {
		i8 { u64(value) }
		i16 { u64(value) }
		int { u64(value) }
		i64 { u64(value) }
		u8 { u64(value) }
		u16 { u64(value) }
		u32 { u64(value) }
		u64 { u64(value) }
		bool { u64(value) }
		f32 { u64(value) }
		f64 { u64(value) }
		else { 0 }
	}
}

fn row_primitive_to_f32(value Primitive) f32 {
	return match value {
		i8 { f32(value) }
		i16 { f32(value) }
		int { f32(value) }
		i64 { f32(value) }
		u8 { f32(value) }
		u16 { f32(value) }
		u32 { f32(value) }
		u64 { f32(value) }
		bool { f32(value) }
		f32 { value }
		f64 { f32(value) }
		else { 0 }
	}
}

fn row_primitive_to_f64(value Primitive) f64 {
	return match value {
		i8 { f64(value) }
		i16 { f64(value) }
		int { f64(value) }
		i64 { f64(value) }
		u8 { f64(value) }
		u16 { f64(value) }
		u32 { f64(value) }
		u64 { f64(value) }
		bool { f64(value) }
		f32 { f64(value) }
		f64 { value }
		else { 0 }
	}
}

fn row_primitive_to_bool(value Primitive) bool {
	return match value {
		i8 { value != 0 }
		i16 { value != 0 }
		int { value != 0 }
		i64 { value != 0 }
		u8 { value != 0 }
		u16 { value != 0 }
		u32 { value != 0 }
		u64 { value != 0 }
		bool { value }
		f32 { value != 0 }
		f64 { value != 0 }
		else { false }
	}
}

// Keep the remaining dynamic sum type casts outside model field loops. Inlining
// `value as Type` into map_row would repeat the complete cast error switch for
// every string and time field in every model.
@[noinline]
fn row_primitive_to_string(value Primitive) string {
	return value as string
}

@[noinline]
fn row_primitive_to_time(value Primitive) time.Time {
	return value as time.Time
}

@[noinline]
fn row_primitive_to_time_string(value Primitive) !time.Time {
	return time.parse(value as string)!
}

struct MappedRowField {
	typ   int
	index int
}

// row_field_for_mapping shares metadata lookup across model field specializations
// and avoids allocating a filtered metadata array for every field of every row.
fn row_field_for_mapping(meta []TableField, fields []string, hydration_fields []string, name string) ?MappedRowField {
	for field in meta {
		if field.name != name {
			continue
		}
		column := sql_field_name(field)
		index := fields.index(column)
		if index < 0 || column in hydration_fields {
			return none
		}
		return MappedRowField{ typ: field.typ, index: index }
	}
	return none
}

// map_row_scalars maps one row into T without loading relationships.
fn (qb &QueryBuilder[T]) map_row_scalars(row []Primitive) !T {
	mut instance := $zero(T)

	$for field in T.fields {
		$if field.is_embed {
			mut embedded := instance.$(field.name)
			$for sub in field.typ.fields {
				if mapped := row_field_for_mapping(qb.meta, qb.config.fields, qb.hydration_fields, '${field.name}.${sub.name}') {
					value := row[mapped.index]

					if value != Primitive(Null{}) {
						$if sub.unaliased_typ is i8 || sub.unaliased_typ is ?i8 {
							embedded.$(sub.name) = row_primitive_to_i8(value)
						} $else $if sub.unaliased_typ is i16 || sub.unaliased_typ is ?i16 {
							embedded.$(sub.name) = row_primitive_to_i16(value)
						} $else $if sub.unaliased_typ is int || sub.unaliased_typ is ?int {
							embedded.$(sub.name) = row_primitive_to_int(value)
						} $else $if sub.unaliased_typ is $enum {
							embedded = orm_embedded_enum_from_primitive(embedded, sub.name,
								value)
						} $else $if sub.unaliased_typ is i64 || sub.unaliased_typ is ?i64 {
							embedded.$(sub.name) = row_primitive_to_i64(value)
						} $else $if sub.unaliased_typ is u8 || sub.unaliased_typ is ?u8 {
							embedded.$(sub.name) = row_primitive_to_u8(value)
						} $else $if sub.unaliased_typ is u16 || sub.unaliased_typ is ?u16 {
							embedded.$(sub.name) = row_primitive_to_u16(value)
						} $else $if sub.unaliased_typ is u32 || sub.unaliased_typ is ?u32 {
							embedded.$(sub.name) = row_primitive_to_u32(value)
						} $else $if sub.unaliased_typ is u64 || sub.unaliased_typ is ?u64 {
							embedded.$(sub.name) = row_primitive_to_u64(value)
						} $else $if sub.unaliased_typ is f32 || sub.unaliased_typ is ?f32 {
							embedded.$(sub.name) = row_primitive_to_f32(value)
						} $else $if sub.unaliased_typ is f64 || sub.unaliased_typ is ?f64 {
							embedded.$(sub.name) = row_primitive_to_f64(value)
						} $else $if sub.unaliased_typ is bool || sub.unaliased_typ is ?bool {
							embedded.$(sub.name) = row_primitive_to_bool(value)
						} $else $if sub.unaliased_typ is string || sub.unaliased_typ is ?string {
							embedded.$(sub.name) = row_primitive_to_string(value)
						} $else $if sub.unaliased_typ is time.Time || sub.unaliased_typ is ?time.Time {
							if mapped.typ == time_ {
								embedded.$(sub.name) = row_primitive_to_time(value)
							} else if mapped.typ == type_string {
								embedded.$(sub.name) = row_primitive_to_time_string(value)!
							}
						}
					}
				}
			}
			instance.$(field.name) = embedded
		} $else {
			if mapped := row_field_for_mapping(qb.meta, qb.config.fields, qb.hydration_fields, field.name) {
				value := row[mapped.index]

				$if field.typ is $option {
					if value == Primitive(Null{}) {
						instance.$(field.name) = none
					}
				}
				if value != Primitive(Null{}) {
					$if field.unaliased_typ is i8 || field.unaliased_typ is ?i8 {
						instance.$(field.name) = row_primitive_to_i8(value)
					} $else $if field.unaliased_typ is i16 || field.unaliased_typ is ?i16 {
						instance.$(field.name) = row_primitive_to_i16(value)
					} $else $if field.unaliased_typ is int || field.unaliased_typ is ?int {
						instance.$(field.name) = row_primitive_to_int(value)
					} $else $if field.unaliased_typ is $enum {
						instance.$(field.name) = orm_enum_i64_from_primitive(value,
							instance.$(field.name))
					} $else $if field.unaliased_typ is i64 || field.unaliased_typ is ?i64 {
						instance.$(field.name) = row_primitive_to_i64(value)
					} $else $if field.unaliased_typ is u8 || field.unaliased_typ is ?u8 {
						instance.$(field.name) = row_primitive_to_u8(value)
					} $else $if field.unaliased_typ is u16 || field.unaliased_typ is ?u16 {
						instance.$(field.name) = row_primitive_to_u16(value)
					} $else $if field.unaliased_typ is u32 || field.unaliased_typ is ?u32 {
						instance.$(field.name) = row_primitive_to_u32(value)
					} $else $if field.unaliased_typ is u64 || field.unaliased_typ is ?u64 {
						instance.$(field.name) = row_primitive_to_u64(value)
					} $else $if field.unaliased_typ is f32 || field.unaliased_typ is ?f32 {
						instance.$(field.name) = row_primitive_to_f32(value)
					} $else $if field.unaliased_typ is f64 || field.unaliased_typ is ?f64 {
						instance.$(field.name) = row_primitive_to_f64(value)
					} $else $if field.unaliased_typ is bool || field.unaliased_typ is ?bool {
						instance.$(field.name) = row_primitive_to_bool(value)
					} $else $if field.unaliased_typ is string || field.unaliased_typ is ?string {
						instance.$(field.name) = row_primitive_to_string(value)
					} $else $if field.unaliased_typ is time.Time || field.unaliased_typ is ?time.Time {
						if mapped.typ == time_ {
							instance.$(field.name) = row_primitive_to_time(value)
						} else if mapped.typ == type_string {
							instance.$(field.name) = row_primitive_to_time_string(value)!
						}
					}
				}
			}
		}
	}
	mut preload_offset := qb.config.fields.len
	for preload in qb.config.preloads {
		lookup_index := qb.config.fields.index(preload.lookup_col)
		if lookup_index >= 0 && lookup_index < row.len
			&& orm_relation_lookup_key_has_value(row[lookup_index]) {
			$for field in T.fields {
				if field.name == preload.field {
					$if field.typ is $option {
					} $else $if field.unaliased_typ is $struct {
						instance.$(field.name) = joined_relation(row, preload_offset,
							preload.fields, qb.conn, instance.$(field.name))!
					}
				}
			}
		}
		preload_offset += preload.fields.len
	}
	return instance
}

// map_row maps one row into T, loading requested relationships.
fn (qb &QueryBuilder[T]) map_row(row []Primitive) !T {
	mut rows := [qb.map_row_scalars(row)!]
	load_relations[T](mut rows, [row], qb, qb.relation_load_mode, qb.include_paths)!
	return rows[0]
}

// prepare QueryBuilder, ready for gen SQL
fn (qb_ &QueryBuilder[T]) prepare() ! {
	mut qb := unsafe { qb_ }
	prepare_query(qb.meta, qb.where, qb.builder_error, @FN, mut qb.config)!
}

// Query preparation uses the resolved field metadata, so it can be shared by all
// model types just like condition parsing.
fn prepare_query(meta []TableField, where QueryData, builder_error string, caller string, mut config SelectConfig) ! {
	if builder_error.len > 0 {
		return error(builder_error)
	}

	// check for mismatch `(` and `)`
	for p in where.parentheses {
		if p[1] == -1 {
			return error('${caller}(): missing `)`')
		}
	}

	// auto fill field's names if not set by `select`
	if config.fields.len == 0 {
		for field in meta {
			if !field.is_arr {
				config.fields << sql_field_name(field)
			}
		}
	}

	if config.select_exprs.len != config.fields.len {
		mut select_exprs := []string{cap: config.fields.len}
		for f in config.fields {
			mut select_expr := f
			for ff in meta {
				if sql_field_name(ff) == f {
					select_expr = sql_field_select_expr(ff)
					break
				}
			}
			select_exprs << select_expr
		}
		config.select_exprs = select_exprs
	}

	if config.types.len == 0 {
		// set field's types
		mut types := []int{cap: config.fields.len}
		for f in config.fields {
			for ff in meta {
				if sql_field_name(ff) == f {
					types << ff.typ
				}
			}
		}
		config.types = types
	}
}

fn (qb &QueryBuilder[T]) get_meta_field_by_sql_name(field string) ?TableField {
	for meta_field in qb.meta {
		if sql_field_name(meta_field) == field {
			return meta_field
		}
	}
	return none
}

fn is_numeric_type_idx(typ int) bool {
	return typ in nums || typ in num64 || typ in float
}

fn is_min_max_supported_type_idx(typ int) bool {
	return is_numeric_type_idx(typ) || typ == type_string || typ == time_
}

fn (qb &QueryBuilder[T]) validate_aggregate_field(kind AggregateKind, field string) !TableField {
	meta_field := qb.get_meta_field_by_sql_name(field) or {
		return error("${@FN}(): table `${qb.config.table}` has no field's name: `${field}`")
	}
	match kind {
		.sum, .avg {
			if !is_numeric_type_idx(meta_field.typ) {
				msg := match kind {
					.sum { '${@FN}(): `sum` requires a numeric field' }
					.avg { '${@FN}(): `avg` requires a numeric field' }
					else { '${@FN}(): aggregate requires a numeric field' }
				}

				return error(msg)
			}
		}
		.min, .max {
			if !is_min_max_supported_type_idx(meta_field.typ) {
				msg := match kind {
					.min { '${@FN}(): `min` requires a numeric, string, or time.Time field' }
					.max { '${@FN}(): `max` requires a numeric, string, or time.Time field' }
					else { '${@FN}(): aggregate requires a numeric, string, or time.Time field' }
				}

				return error(msg)
			}
		}
		else {}
	}

	return meta_field
}

fn (qb &QueryBuilder[T]) build_aggregate_config(kind AggregateKind, field string) !SelectConfig {
	if qb.config.has_distinct && kind != .count {
		return error('${@FN}(): aggregate `${kind.to_str()}` with `distinct()` is not supported; use `count()` or `distinct()!.query()`')
	}
	mut cfg := qb.config
	// A scalar aggregate returns one row. Pagination would apply to that row.
	cfg.has_order = false
	cfg.has_limit = false
	cfg.has_offset = false
	cfg.aggregate_kind = kind
	cfg.aggregate_field = ''
	cfg.fields = []
	cfg.types = []
	if kind == .count {
		cfg.types = [type_idx['int']]
		return cfg
	}

	meta_field := qb.validate_aggregate_field(kind, field)!
	cfg.aggregate_field = if cfg.joins.len > 0 {
		table_qualified_field(cfg.table.name, field)
	} else {
		field
	}
	cfg.fields = [field]
	mut result_type := meta_field.typ
	if kind == .avg || (kind == .sum && result_type == type_idx['f32']) {
		result_type = type_idx['f64']
	} else if kind == .sum && result_type in [type_idx['i8'], type_idx['i16'], type_idx['u8'],
		type_idx['u16'], type_idx['u32']] {
		result_type = type_idx['i64']
	}
	cfg.types = [result_type]
	return cfg
}

fn primitive_to_aggregate_value(value Primitive) AggregateValue {
	return if value == Primitive(Null{}) {
		AggregateValue{}
	} else {
		AggregateValue{
			has_value: true
			value:     value
		}
	}
}

// as_int returns the aggregate value as `int`, or `none` when it is null or not numeric.
pub fn (value AggregateValue) as_int() ?int {
	if !value.has_value {
		return none
	}
	return match value.value {
		i8 { int(value.value) }
		i16 { int(value.value) }
		int { value.value }
		i64 { int(value.value) }
		u8 { int(value.value) }
		u16 { int(value.value) }
		u32 { int(value.value) }
		u64 { int(value.value) }
		f32 { int(value.value) }
		f64 { int(value.value) }
		else { return none }
	}
}

// as_f64 returns the aggregate value as `f64`, or `none` when it is null or not numeric.
pub fn (value AggregateValue) as_f64() ?f64 {
	if !value.has_value {
		return none
	}
	return match value.value {
		i8 { f64(value.value) }
		i16 { f64(value.value) }
		int { f64(value.value) }
		i64 { f64(value.value) }
		u8 { f64(value.value) }
		u16 { f64(value.value) }
		u32 { f64(value.value) }
		u64 { f64(value.value) }
		f32 { f64(value.value) }
		f64 { value.value }
		else { return none }
	}
}

// as_string returns the aggregate value as `string`, or `none` when it is null or not a string.
pub fn (value AggregateValue) as_string() ?string {
	if !value.has_value {
		return none
	}
	return match value.value {
		string { value.value }
		else { return none }
	}
}

// as_time returns the aggregate value as `time.Time`, or `none` when it is null or not a time.
pub fn (value AggregateValue) as_time() ?time.Time {
	if !value.has_value {
		return none
	}
	return match value.value {
		time.Time { value.value }
		else { return none }
	}
}

// query runs the query, loads requested relationships, and resets the builder.
pub fn (qb_ &QueryBuilder[T]) query() ![]T {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.ensure_keys_for_includes()!
	qb.ensure_preloads()!
	qb.prepare()!
	for preload in qb.config.preloads {
		qb.config.types << preload.types
	}
	rows := qb.select_rows()!
	mut result := []T{cap: rows.len}
	for row in rows {
		result << qb.map_row_scalars(row)!
	}
	load_relations[T](mut result, rows, qb, qb.relation_load_mode, qb.include_paths)!
	return result
}

// count returns the number of matching rows.
pub fn (qb_ &QueryBuilder[T]) count() !int {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	count_config := qb.build_aggregate_config(.count, '')!
	mut result := [][]Primitive{}
	if plan := qb.plan {
		count_plan := &SqlQuery{
			...plan
			count_rows: true
		}
		if qb.conn is PlanConnection {
			mut pc := qb.conn as PlanConnection
			result = pc.select_plan(count_config, count_plan)!
		} else {
			return error('orm: full-SQL plan requires a PlanConnection (connection does not support select_plan)')
		}
	} else if qb.config.has_distinct {
		mut distinct_config := qb.config
		// count() ignores ordering and pagination, like the non-distinct path.
		distinct_config.has_order = false
		distinct_config.has_limit = false
		distinct_config.has_offset = false
		mut distinct_plan := sql_query_from_select(distinct_config, qb.where, QueryData{})
		distinct_plan.count_rows = true
		if qb.conn is PlanConnection {
			mut pc := qb.conn as PlanConnection
			result = pc.select_plan(count_config, distinct_plan)!
		} else {
			rows := qb.conn.select(distinct_config, QueryData{}, qb.where)!
			result = [[Primitive(rows.len)]]
		}
	} else {
		result = qb.conn.select(count_config, QueryData{}, qb.where)!
	}

	if result.len == 0 || result[0].len == 0 {
		return 0
	}
	count_val := result[0][0]
	return match count_val {
		int { count_val }
		i64 { int(count_val) }
		u64 { int(count_val) }
		else { return error('${@FN}(): invalid count result type') }
	}
}

// sum returns the sum of the field values as an `AggregateValue`.
pub fn (qb_ &QueryBuilder[T]) sum(field string) !AggregateValue {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	qb.validate_aggregate_field(.sum, field)!
	cfg := qb.build_aggregate_config(.sum, field)!
	result := qb.conn.select(cfg, QueryData{}, qb.where)!
	if result.len == 0 || result[0].len == 0 {
		return AggregateValue{}
	}
	return primitive_to_aggregate_value(result[0][0])
}

// min returns the smallest field value as an `AggregateValue`.
pub fn (qb_ &QueryBuilder[T]) min(field string) !AggregateValue {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	qb.validate_aggregate_field(.min, field)!
	cfg := qb.build_aggregate_config(.min, field)!
	result := qb.conn.select(cfg, QueryData{}, qb.where)!
	if result.len == 0 || result[0].len == 0 {
		return AggregateValue{}
	}
	return primitive_to_aggregate_value(result[0][0])
}

// max returns the largest field value as an `AggregateValue`.
pub fn (qb_ &QueryBuilder[T]) max(field string) !AggregateValue {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	qb.validate_aggregate_field(.max, field)!
	cfg := qb.build_aggregate_config(.max, field)!
	result := qb.conn.select(cfg, QueryData{}, qb.where)!
	if result.len == 0 || result[0].len == 0 {
		return AggregateValue{}
	}
	return primitive_to_aggregate_value(result[0][0])
}

// avg returns the average field value as an `AggregateValue`.
pub fn (qb_ &QueryBuilder[T]) avg(field string) !AggregateValue {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	qb.validate_aggregate_field(.avg, field)!
	cfg := qb.build_aggregate_config(.avg, field)!
	result := qb.conn.select(cfg, QueryData{}, qb.where)!
	if result.len == 0 || result[0].len == 0 {
		return AggregateValue{}
	}
	return primitive_to_aggregate_value(result[0][0])
}

// insert insert a record into the database
pub fn (qb_ &QueryBuilder[T]) insert[T](value T) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	_ = qb.insert_value_with_fields(value, []string{})!
	return qb
}

fn (qb_ &QueryBuilder[T]) v_sql_insert_and_last_id(value T) !int {
	mut qb := unsafe { qb_ }
	key := qb.insert_value_with_fields(value, []string{})!
	return qb.inserted_last_id(key)
}

fn (qb_ &QueryBuilder[T]) v_sql_insert_with_fields_and_last_id(value T, initialized_fields []string) !int {
	mut qb := unsafe { qb_ }
	key := qb.insert_value_with_sql_fields(value, initialized_fields)!
	return qb.inserted_last_id(key)
}

fn (qb_ &QueryBuilder[T]) v_sql_insert_many_and_last_id(values []T) !int {
	mut qb := unsafe { qb_ }
	key := qb.insert_many_values(values)!
	return qb.inserted_last_id(key)
}

// inserted_last_id reuses the resolved serial key for `sql db { insert ... }`.
// It may be supplied explicitly or read from the driver before inserting children.
fn (qb &QueryBuilder[T]) inserted_last_id(key Primitive) int {
	if primary := find_save_primary_field_name(qb.meta) {
		if !primary_field_is_serial(qb.meta, primary) {
			mut conn := qb.conn
			return conn.last_id()
		}
	}
	return primitive_to_int(key)
}

fn (qb_ &QueryBuilder[T]) v_sql_create_and_zero() !int {
	qb_.create()!
	return 0
}

fn (qb_ &QueryBuilder[T]) v_sql_drop_and_zero() !int {
	qb_.drop()!
	return 0
}

fn v_sql_create_table[T](conn Connection, attrs []VAttribute) !int {
	mut qb := new_query_internal[T](conn)
	for attr in attrs {
		if attr_name_matches(attr.name, 'table') && attr.has_arg {
			qb.config.table.name = trim_attr_arg(attr.arg)
			break
		}
	}
	qb.conn.create(qb.config.table, qb.meta)!
	return 0
}

fn v_sql_drop_table[T](conn Connection, attrs []VAttribute) !int {
	mut qb := new_query_internal[T](conn)
	for attr in attrs {
		if attr_name_matches(attr.name, 'table') && attr.has_arg {
			qb.config.table.name = trim_attr_arg(attr.arg)
			break
		}
	}
	qb.conn.drop(qb.config.table)!
	return 0
}

fn (qb_ &QueryBuilder[T]) v_sql_upsert_and_last_id(value T, initialized_fields []string) !int {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	data := filter_sql_insert_default_fields(qb.fill_insert_data_with_fields(value,
		initialized_fields)!, qb.meta, initialized_fields)
	conflict_groups := qb.v_sql_upsert_conflict_groups()
	prepared := prepare_upsert(data, conflict_groups)
	if !prepared.valid {
		upsert_missing_conflict_error(qb.config.table)!
	}
	mut count_config := qb.build_aggregate_config(.count, '')!
	count_config.has_where = true
	count_result := qb.conn.select(count_config, QueryData{}, prepared.where)!
	count := upsert_count(count_result)
	if count == 0 {
		qb.conn.insert(qb.config.table, prepared.insert_data)!
	} else if count == 1 {
		update_data := filter_insert_only_update_fields(prepared.insert_data, qb.meta)
		if update_data.fields.len > 0 {
			qb.conn.update(qb.config.table, update_data, prepared.where)!
		}
	} else {
		upsert_ambiguous_error(qb.config.table)!
	}
	return qb.conn.last_id()
}

fn (qb &QueryBuilder[T]) v_sql_upsert_conflict_groups() [][]string {
	mut groups := [][]string{}
	for field in qb.meta {
		for attr in field.attrs {
			if attr_name_matches(attr.name, 'primary') || attr_name_matches(attr.name, 'unique') {
				groups << [sql_field_name(field)]
				break
			}
		}
	}
	for attr in qb.config.table.attrs {
		if attr_name_matches(attr.name, 'unique_key') && attr.has_arg {
			mut group := []string{}
			for field in trim_attr_arg(attr.arg).split(',') {
				name := field.trim_space()
				if name.len > 0 {
					group << qb.v_sql_field_name(name)
				}
			}
			if group.len > 0 {
				groups << group
			}
		}
	}
	return groups
}

// insert_many insert records into the database
// Uses batch INSERT for efficiency when inserting multiple records.
pub fn (qb_ &QueryBuilder[T]) insert_many[T](values []T) !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	_ = qb.insert_many_values(values)!
	return qb
}

// insert_many_values inserts `values` and returns the primary key of the last one.
// It uses one batch INSERT when the records have no serial/default fields that
// need per-row handling, and falls back to one insert per record otherwise.
fn (qb_ &QueryBuilder[T]) insert_many_values(values []T) !Primitive {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	if values.len == 0 {
		return error('insert_many(): `insert` need at least one record')
	}
	mut batch := qb.fill_insert_data_with_fields(values[0], []string{})!
	batch.batch_rows = values.len
	mut key := Primitive(Null{})
	// Without a primary field, a record's key is the driver's last_id(), which a batch
	// INSERT reports only for its last row; records with child relations need their own.
	has_primary := if _ := find_save_primary_field_name(qb.meta) { true } else { false }
	needs_row_keys := !has_primary && orm_type_has_child_relations[T]()
	if batch.auto_fields.len > 0 || needs_row_keys {
		for value in values {
			key = qb.insert_value_with_fields(value, []string{})!
		}
		return key
	}
	for i in 1 .. values.len {
		next := qb.fill_insert_data_with_fields(values[i], []string{})!
		for d in next.data {
			batch.data << d
		}
	}
	qb.conn.insert(qb.config.table, batch)!
	for value in values {
		data := fill_data_with_struct[T](value, qb.meta)
		key = qb.inserted_primary_value(value, data)
		qb.insert_child_relations(value, key, []string{})!
	}
	return key
}

// save updates mapped fields except immutable fields, using the primary key or `id`.
pub fn save[T](conn Connection, value T) ! {
	mut qb := new_query_internal[T](conn)
	data, where := build_save_query_data[T](qb.meta, qb.config.table.name, value)!
	qb.conn.update(qb.config.table, data, where)!
}

fn build_save_query_data[T](meta []TableField, table_name string, value T) !(QueryData, QueryData) {
	data := fill_data_with_struct[T](value, meta)
	if data.fields.len != data.data.len {
		return error('${@FN}(): table `${table_name}` contains fields that `save` cannot map automatically')
	}
	primary_field_name := find_save_primary_field_name(meta) or {
		return error('${@FN}(): table `${table_name}` needs a primary key or `id` field to use `save`')
	}
	mut update_data := QueryData{}
	mut where_data := QueryData{
		kinds: [.eq]
	}
	for i, field_name in data.fields {
		if field_name == primary_field_name {
			where_data.fields << field_name
			where_data.data << data.data[i]
			continue
		}
		if orm_immutable_field(meta, field_name) != none {
			continue
		}
		update_data.fields << field_name
		update_data.data << data.data[i]
	}
	if where_data.fields.len == 0 {
		return error('${@FN}(): struct value is missing the primary key field `${primary_field_name}`')
	}
	if update_data.fields.len == 0 {
		return error('${@FN}(): no updatable fields were found for table `${table_name}`')
	}
	return update_data, where_data
}

fn orm_immutable_field(meta []TableField, name string) ?TableField {
	// Callers have already mapped V field names to their SQL column names.
	for field in meta {
		for attr in field.attrs {
			if attr.name in ['immutable', 'sql_insert_only']
				&& sql_field_name(field).to_lower() == name.to_lower() {
				return field
			}
		}
	}
	return none
}

fn validate_update_fields[T](meta []TableField, fields []string) ! {
	for name in fields {
		if field := orm_immutable_field(meta, name) {
			return error('ORM: cannot update insert-only field `${T.name}.${field.name}` (@[immutable])')
		}
	}
}

fn filter_insert_only_update_fields(data QueryData, meta []TableField) QueryData {
	mut out := QueryData{}
	for i, name in data.fields {
		if orm_immutable_field(meta, name) != none {
			continue
		}
		out.fields << name
		out.data << data.data[i]
		if i < data.types.len {
			out.types << data.types[i]
		}
	}
	return out
}

fn find_save_primary_field_name(meta []TableField) ?string {
	for field in meta {
		for attr in field.attrs {
			if attr_name_matches(attr.name, 'primary') {
				return sql_field_name(field)
			}
		}
	}
	for field in meta {
		field_name := sql_field_name(field)
		if field.name == 'id' || field_name == 'id' {
			return field_name
		}
	}
	return none
}

fn primary_field_is_serial(meta []TableField, primary string) bool {
	for field in meta {
		if sql_field_name(field) == primary {
			return sql_field_type(field) == serial
		}
	}
	return false
}

fn orm_type_name_is_time(name string) bool {
	clean := name.trim_left('?')
	return clean == 'time.Time'
}

fn orm_type_name_is_optional_array(name string) bool {
	return name.starts_with('?[]')
}

fn orm_field_fkey(attrs []string) string {
	for attr in attrs {
		name, arg, has_arg := orm_attr_name_arg(attr)
		if has_arg && name == 'fkey' {
			return trim_attr_arg(arg)
		}
	}
	return ''
}

fn orm_field_sql_name(attrs []string, field_name string) string {
	for attr in attrs {
		name, arg, has_arg := orm_attr_name_arg(attr)
		if has_arg && name == 'sql' {
			sql_name := trim_attr_arg(arg)
			if sql_name.len > 0
				&& sql_name !in ['serial', 'i8', 'i16', 'int', 'i64', 'u8', 'u16', 'u32', 'u64',
					'f32', 'f64', 'bool', 'string'] {
				return sql_name
			}
		}
	}
	return field_name
}

// orm_field_is_skipped reports whether the attributes of a field keep it out of the table.
fn orm_field_is_skipped(attrs []string) bool {
	for attr in attrs {
		name, arg, has_arg := orm_attr_name_arg(attr)
		if (!has_arg && name == 'skip') || (has_arg && name == 'sql' && trim_attr_arg(arg) == '-') {
			return true
		}
	}
	return false
}

fn orm_relation_field_enabled(field string, initialized_fields []string) bool {
	return initialized_fields.len == 0 || '*' in initialized_fields || field in initialized_fields
}

fn orm_field_has_default(field TableField) bool {
	if field.default_val != '' {
		return true
	}
	for attr in field.attrs {
		if attr_name_matches(attr.name, 'default') {
			return true
		}
	}
	return false
}

fn orm_field_has_reference(field TableField) bool {
	for attr in field.attrs {
		if attr_name_matches(attr.name, 'references') {
			return true
		}
	}
	return false
}

fn orm_sql_insert_field_initialized(field TableField, initialized_fields []string) bool {
	return '*' in initialized_fields || field.name in initialized_fields
		|| sql_field_name(field) in initialized_fields
}

fn filter_sql_insert_default_fields(data QueryData, meta []TableField, initialized_fields []string) QueryData {
	mut auto_fields := map[int]bool{}
	for index in data.auto_fields {
		auto_fields[index] = true
	}
	mut filtered := QueryData{
		batch_rows: data.batch_rows
		batch_key:  data.batch_key
	}
	for i, field_name in data.fields {
		mut skip := false
		for field in meta {
			if sql_field_name(field) == field_name {
				skip = (orm_field_has_default(field) || orm_field_has_reference(field))
					&& !orm_sql_insert_field_initialized(field, initialized_fields)
				break
			}
		}
		if skip {
			continue
		}
		new_index := filtered.fields.len
		filtered.fields << field_name
		if i < data.data.len {
			filtered.data << data.data[i]
		}
		if i < data.types.len {
			filtered.types << data.types[i]
		}
		if i < data.kinds.len {
			filtered.kinds << data.kinds[i]
		}
		if i < data.is_and.len {
			filtered.is_and << data.is_and[i]
		}
		if i in auto_fields {
			filtered.auto_fields << new_index
		}
	}
	filtered.parentheses = data.parentheses
	return filtered
}

fn (qb &QueryBuilder[T]) selected_primary_value(row []Primitive) ?Primitive {
	return primary_value_from_row(qb.meta, qb.config.fields, row)
}

// primary_value_from_row is shared by all models; only metadata and the row are needed.
fn primary_value_from_row(meta []TableField, fields []string, row []Primitive) ?Primitive {
	primary := find_save_primary_field_name(meta) or { return none }
	index := fields.index(primary)
	if index < 0 || index >= row.len {
		return none
	}
	return row[index]
}

fn (qb &QueryBuilder[T]) inserted_primary_value(value T, data QueryData) Primitive {
	mut conn := qb.conn
	primary := find_save_primary_field_name(qb.meta) or { return Primitive(conn.last_id()) }
	index := data.fields.index(primary)
	if primary_field_is_serial(qb.meta, primary) {
		// Consume the per-insert ID once even on pooled drivers such as db.pg.DB.
		// Only use it when the INSERT omitted the serial key.
		id := conn.last_id()
		if index >= 0 && index < data.data.len && !should_skip_insert_auto_field(data.data[index]) {
			return data.data[index]
		}
		return Primitive(id)
	}
	if index >= 0 && index < data.data.len {
		return data.data[index]
	}
	return field_primitive_by_sql_name[T](value, primary)
}

fn field_primitive_by_sql_name[T](value T, sql_name string) Primitive {
	$for field in T.fields {
		if field.name == sql_name || orm_field_sql_name(field.attrs, field.name) == sql_name {
			return primitive_from_field_value(value.$(field.name))
		}
	}
	return Primitive(Null{})
}

fn v_sql_struct_primary_primitive[T](value T) Primitive {
	meta := struct_meta[T]()
	primary := find_save_primary_field_name(meta) or { return Primitive(Null{}) }
	return field_primitive_by_sql_name[T](value, primary)
}

fn v_sql_optional_struct_primary_primitive[T](value ?T) Primitive {
	if sub := value {
		return v_sql_struct_primary_primitive[T](sub)
	}
	return null_primitive
}

fn primitive_from_field_value[V](value V) Primitive {
	$if V is bool {
		return bool_to_primitive(value)
	} $else $if V is f32 {
		return f32_to_primitive(value)
	} $else $if V is f64 {
		return f64_to_primitive(value)
	} $else $if V is i8 {
		return i8_to_primitive(value)
	} $else $if V is i16 {
		return i16_to_primitive(value)
	} $else $if V is int {
		return int_to_primitive(value)
	} $else $if V is i64 {
		return i64_to_primitive(value)
	} $else $if V is u8 {
		return u8_to_primitive(value)
	} $else $if V is u16 {
		return u16_to_primitive(value)
	} $else $if V is u32 {
		return u32_to_primitive(value)
	} $else $if V is u64 {
		return u64_to_primitive(value)
	} $else $if V is string {
		return string_to_primitive(value)
	} $else $if V is time.Time {
		return time_to_primitive(value)
	} $else $if V is $enum {
		return i64_to_primitive(i64(value))
	} $else {
		return Primitive(Null{})
	}
}

fn set_field_from_primitive[T](mut value T, field_name string, primitive Primitive) {
	$for field in T.fields {
		if field.name == field_name || orm_field_sql_name(field.attrs, field.name) == field_name {
			$if field.typ is $option {
				if primitive == Primitive(Null{}) {
					value.$(field.name) = none
					return
				}
			}
			if primitive == Primitive(Null{}) {
				return
			}
			$if field.unaliased_typ is bool || field.unaliased_typ is ?bool {
				value.$(field.name) = primitive_to_bool(primitive)
			} $else $if field.unaliased_typ is f32 || field.unaliased_typ is ?f32 {
				value.$(field.name) = f32(primitive_to_f64(primitive))
			} $else $if field.unaliased_typ is f64 || field.unaliased_typ is ?f64 {
				value.$(field.name) = primitive_to_f64(primitive)
			} $else $if field.unaliased_typ is i8 || field.unaliased_typ is ?i8 {
				value.$(field.name) = i8(primitive_to_int(primitive))
			} $else $if field.unaliased_typ is i16 || field.unaliased_typ is ?i16 {
				value.$(field.name) = i16(primitive_to_int(primitive))
			} $else $if field.unaliased_typ is int || field.unaliased_typ is ?int {
				value.$(field.name) = primitive_to_int(primitive)
			} $else $if field.unaliased_typ is $enum {
				value.$(field.name) = orm_enum_i64_from_primitive(primitive, value.$(field.name))
			} $else $if field.unaliased_typ is i64 || field.unaliased_typ is ?i64 {
				value.$(field.name) = i64(primitive_to_int(primitive))
			} $else $if field.unaliased_typ is u8 || field.unaliased_typ is ?u8 {
				value.$(field.name) = u8(primitive_to_int(primitive))
			} $else $if field.unaliased_typ is u16 || field.unaliased_typ is ?u16 {
				value.$(field.name) = u16(primitive_to_int(primitive))
			} $else $if field.unaliased_typ is u32 || field.unaliased_typ is ?u32 {
				value.$(field.name) = u32(primitive_to_int(primitive))
			} $else $if field.unaliased_typ is u64 || field.unaliased_typ is ?u64 {
				value.$(field.name) = u64(primitive_to_int(primitive))
			} $else $if field.unaliased_typ is string || field.unaliased_typ is ?string {
				value.$(field.name) = primitive_to_string(primitive)
			}
		}
	}
}

fn primitive_to_bool(value Primitive) bool {
	return match value {
		bool { value }
		else { primitive_to_int(value) != 0 }
	}
}

fn primitive_to_int(value Primitive) int {
	return match value {
		i8 { int(value) }
		i16 { int(value) }
		int { value }
		i64 { int(value) }
		u8 { int(value) }
		u16 { int(value) }
		u32 { int(value) }
		u64 { int(value) }
		bool { int(value) }
		f32 { int(value) }
		f64 { int(value) }
		else { 0 }
	}
}

fn primitive_to_f64(value Primitive) f64 {
	return match value {
		i8 { f64(value) }
		i16 { f64(value) }
		int { f64(value) }
		i64 { f64(value) }
		u8 { f64(value) }
		u16 { f64(value) }
		u32 { f64(value) }
		u64 { f64(value) }
		bool { f64(int(value)) }
		f32 { f64(value) }
		f64 { value }
		else { 0.0 }
	}
}

fn primitive_to_string(value Primitive) string {
	return match value {
		string { value }
		else { '' }
	}
}

fn primitive_to_i64(value Primitive) i64 {
	return match value {
		i8 { i64(value) }
		i16 { i64(value) }
		int { i64(value) }
		i64 { value }
		u8 { i64(value) }
		u16 { i64(value) }
		u32 { i64(value) }
		u64 { i64(value) }
		bool { i64(value) }
		f32 { i64(value) }
		f64 { i64(value) }
		else { 0 }
	}
}

// orm_enum_i64_from_primitive maps a value read back from a database onto the numeric
// value of the enum field it is assigned to. V's ORM stores enums as integers, but a
// database can also return the *label* of a native enum column (`CREATE TYPE ... AS ENUM`
// in PostgreSQL, `ENUM(...)` in MySQL, or a plain `TEXT` column in SQLite), so labels are
// matched against the names of the enum values too. Labels that match no enum value and
// are not numeric leave the field untouched.
fn orm_enum_i64_from_primitive[E](value Primitive, current E) i64 {
	if value is string {
		$for item in E.values {
			if value == item.name {
				return i64(item.value)
			}
		}
		return strconv.atoi64(value.trim_space()) or { i64(current) }
	}
	return primitive_to_i64(value)
}

// orm_embedded_enum_from_primitive returns a copy of the embedded struct `current`, with
// its enum field `field_name` set from a value read back from a database. It exists
// because the enum type of a field of an *embedded* struct can only be reached through a
// value of that struct.
fn orm_embedded_enum_from_primitive[S](current S, field_name string, value Primitive) S {
	mut res := current
	$for f in S.fields {
		$if f.unaliased_typ is $enum {
			if f.name == field_name {
				res.$(f.name) = orm_enum_i64_from_primitive(value, current.$(f.name))
			}
		}
	}
	return res
}

fn orm_relation_lookup_key_has_value(value Primitive) bool {
	return match value {
		Null { false }
		string { value.len > 0 }
		i8 { value != 0 }
		i16 { value != 0 }
		int { value != 0 }
		i64 { value != 0 }
		u8 { value != 0 }
		u16 { value != 0 }
		u32 { value != 0 }
		u64 { value != 0 }
		f32 { value != 0 }
		f64 { value != 0 }
		else { true }
	}
}

fn primitive_for_field[U](value Primitive, field_name string) Primitive {
	$for field in U.fields {
		if field.name == field_name || orm_field_sql_name(field.attrs, field.name) == field_name {
			$if field.unaliased_typ is bool || field.unaliased_typ is ?bool {
				return Primitive(primitive_to_int(value) != 0)
			} $else $if field.unaliased_typ is f32 || field.unaliased_typ is ?f32 {
				return Primitive(f32(primitive_to_f64(value)))
			} $else $if field.unaliased_typ is f64 || field.unaliased_typ is ?f64 {
				return Primitive(primitive_to_f64(value))
			} $else $if field.unaliased_typ is i8 || field.unaliased_typ is ?i8 {
				return Primitive(i8(primitive_to_int(value)))
			} $else $if field.unaliased_typ is i16 || field.unaliased_typ is ?i16 {
				return Primitive(i16(primitive_to_int(value)))
			} $else $if field.unaliased_typ is int || field.unaliased_typ is ?int {
				return Primitive(primitive_to_int(value))
			} $else $if field.unaliased_typ is i64 || field.unaliased_typ is ?i64 {
				return Primitive(i64(primitive_to_int(value)))
			} $else $if field.unaliased_typ is u8 || field.unaliased_typ is ?u8 {
				return Primitive(u8(primitive_to_int(value)))
			} $else $if field.unaliased_typ is u16 || field.unaliased_typ is ?u16 {
				return Primitive(u16(primitive_to_int(value)))
			} $else $if field.unaliased_typ is u32 || field.unaliased_typ is ?u32 {
				return Primitive(u32(primitive_to_int(value)))
			} $else $if field.unaliased_typ is u64 || field.unaliased_typ is ?u64 {
				return Primitive(u64(primitive_to_int(value)))
			} $else $if field.unaliased_typ is string || field.unaliased_typ is ?string {
				return Primitive(primitive_to_string(value))
			} $else {
				return value
			}
		}
	}
	return value
}

const relation_batch_size = 500

// RelationBatch holds relationship rows grouped by the key they were loaded with.
struct RelationBatch[T] {
mut:
	grouped  map[string][]T
	raw_rows map[string][][]Primitive
}

// relation_key normalizes a primitive so equal keys from different drivers or
// integer widths group together.
fn relation_key(value Primitive) string {
	return match value {
		int { 'i:${i64(value)}' }
		i64 { 'i:${value}' }
		i8 { 'i:${i64(value)}' }
		i16 { 'i:${i64(value)}' }
		u8 { 'i:${i64(value)}' }
		u16 { 'i:${i64(value)}' }
		u32 { 'i:${i64(value)}' }
		u64 { 'u:${value}' }
		string { 's:${value}' }
		bool { 'b:${value}' }
		f32 { 'f:${value}' }
		f64 { 'f:${value}' }
		else { 'x:${typeof(value).name}' }
	}
}

// distinct_relation_keys keeps the first occurrence of every non-null key.
fn distinct_relation_keys(values []Primitive) []Primitive {
	mut keys := []Primitive{}
	mut seen := map[string]bool{}
	for value in values {
		if value == Primitive(Null{}) {
			continue
		}
		key := relation_key(value)
		if key !in seen {
			seen[key] = true
			keys << value
		}
	}
	return keys
}

// relation_lookup_key returns the lookup value at `index`, or none when the
// index is out of range or the value is empty.
fn relation_lookup_key(row []Primitive, index int) ?Primitive {
	if index < 0 || index >= row.len {
		return none
	}
	value := row[index]
	if !orm_relation_lookup_key_has_value(value) {
		return none
	}
	return value
}

// relation_lookup_keys collects the distinct lookup values of all rows.
fn relation_lookup_keys(raw_rows [][]Primitive, index int) []Primitive {
	mut values := []Primitive{cap: raw_rows.len}
	for row in raw_rows {
		if value := relation_lookup_key(row, index) {
			values << value
		}
	}
	return distinct_relation_keys(values)
}

// regroup_relation_batch re-keys grouped rows from converted field keys back to
// the keys their parents carry.
fn regroup_relation_batch[U](batch RelationBatch[U], originals map[string]string) RelationBatch[U] {
	mut result := RelationBatch[U]{}
	for key, group in batch.grouped {
		target := originals[key] or { key }
		mut target_group := result.grouped[target]
		target_group << group
		result.grouped[target] = target_group
		mut target_rows := result.raw_rows[target]
		target_rows << batch.raw_rows[key]
		result.raw_rows[target] = target_rows
	}
	return result
}

// JoinedPreload locates the joined columns of one relationship in a row.
struct JoinedPreload {
	offset int
	fields []string
}

// preload_offset finds the joined columns of `field` among the preloads.
fn preload_offset(preloads []PreloadConfig, field string) ?JoinedPreload {
	mut offset := 0
	for preload in preloads {
		if preload.field == field {
			return JoinedPreload{
				offset: offset
				fields: preload.fields
			}
		}
		offset += preload.fields.len
	}
	return none
}

// joined_relation maps the joined columns of `U` in `row` into a value, or returns `empty` for a
// row without them: `U{}` does not compile for a struct with required fields.
fn joined_relation[U](row []Primitive, start int, fields []string, conn Connection, empty U) !U {
	end := start + fields.len
	if start < 0 || end > row.len {
		return empty
	}
	mut child_qb := new_query_internal[U](conn)
	child_qb.config.fields = fields
	return child_qb.map_row_scalars(row[start..end])!
}

// load_joined_relations loads the nested relationships of already joined rows.
fn load_joined_relations[U](mut children []U, raw_rows [][]Primitive, conn Connection, fields []string, mode RelationLoadMode, paths [][]string) ! {
	mut child_qb := new_query_internal[U](conn)
	child_qb.config.fields = fields
	child_qb.relation_load_mode = mode
	child_qb.include_paths = paths
	load_relations[U](mut children, raw_rows, child_qb, mode, paths)!
}

// new_relation_query prepares a query for the related type U, with the same
// relationship paths the parent query would pass on.
fn new_relation_query[U](conn Connection, mode RelationLoadMode, paths [][]string) !&QueryBuilder[U] {
	mut qb := new_query_internal[U](conn)
	qb.relation_load_mode = mode
	qb.include_paths = paths
	qb.ensure_keys_for_includes()!
	qb.prepare()!
	return qb
}

// query_relation_batch loads the rows of one relationship for all keys in
// batches, grouping them by the loaded key instead of querying once per parent.
fn query_relation_batch[U](mut conn Connection, keys []Primitive, field string, mode RelationLoadMode, paths [][]string, _ U) !RelationBatch[U] {
	mut batch := RelationBatch[U]{}
	if keys.len == 0 {
		return batch
	}
	mut qb := new_relation_query[U](conn, mode, paths)!
	key_index := qb.config.fields.index(qb.v_sql_field_name(field))
	mut start := 0
	for start < keys.len {
		mut end := start + relation_batch_size
		if end > keys.len {
			end = keys.len
		}
		chunk := keys[start..end]
		if key_index < 0 {
			// The loaded key is not a selected column (e.g. an embedded key):
			// fall back to one query per key, keeping the previous behavior.
			for key in chunk {
				qb.where = QueryData{}
				qb.config.has_where = false
				qb.v_sql_where_primitive(field, .eq, key)
				raw := conn.select(qb.config, qb.data, qb.where) or {
					if mode == .implicit && err.msg().contains('no such table') {
						[][]Primitive{}
					} else {
						return err
					}
				}
				key_str := relation_key(key)
				for row in raw {
					mut group := batch.grouped[key_str]
					group << qb.map_row_scalars(row)!
					batch.grouped[key_str] = group
					mut raw_group := batch.raw_rows[key_str]
					raw_group << row
					batch.raw_rows[key_str] = raw_group
				}
			}
			start = end
			continue
		}
		qb.where = QueryData{}
		qb.config.has_where = false
		qb.v_sql_where_primitive(field, .in, Primitive(chunk))
		raw := conn.select(qb.config, qb.data, qb.where) or {
			if mode == .implicit && err.msg().contains('no such table') {
				return batch
			}
			return err
		}
		for row in raw {
			key := relation_key(row[key_index])
			mut group := batch.grouped[key]
			group << qb.map_row_scalars(row)!
			batch.grouped[key] = group
			mut raw_group := batch.raw_rows[key]
			raw_group << row
			batch.raw_rows[key] = raw_group
		}
		start = end
	}
	if paths.len > 0 || mode == .implicit {
		keys_order := batch.grouped.keys()
		mut children := []U{}
		mut child_rows := [][]Primitive{}
		for key in keys_order {
			children << batch.grouped[key]
			child_rows << batch.raw_rows[key]
		}
		load_relations[U](mut children, child_rows, qb, mode, paths)!
		mut offset := 0
		for key in keys_order {
			count := batch.grouped[key].len
			next := offset + count
			batch.grouped[key] = children[offset..next]
			batch.raw_rows[key] = child_rows[offset..next]
			offset = next
		}
	}
	return batch
}

fn query_relation_array_batch[U](mut conn Connection, keys []Primitive, fkey string, mode RelationLoadMode, paths [][]string, _ []U) !RelationBatch[U] {
	mut converted := []Primitive{cap: keys.len}
	mut originals := map[string]string{}
	for key in keys {
		field_key := primitive_for_field[U](key, fkey)
		converted << field_key
		originals[relation_key(field_key)] = relation_key(key)
	}
	batch := query_relation_batch[U](mut conn, converted, fkey, mode, paths, $zero(U))!
	return regroup_relation_batch(batch, originals)
}

fn query_relation_optional_array_batch[U](mut conn Connection, keys []Primitive, fkey string, mode RelationLoadMode, paths [][]string, _ ?[]U) !RelationBatch[U] {
	return query_relation_array_batch[U](mut conn, keys, fkey, mode, paths, []U{})!
}

fn query_relation_one_batch[U](mut conn Connection, keys []Primitive, mode RelationLoadMode, paths [][]string, _ U) !RelationBatch[U] {
	mut qb := new_relation_query[U](conn, mode, paths)!
	primary := find_save_primary_field_name(qb.meta) or { return RelationBatch[U]{} }
	mut converted := []Primitive{cap: keys.len}
	mut originals := map[string]string{}
	for key in keys {
		field_key := primitive_for_field[U](key, primary)
		converted << field_key
		originals[relation_key(field_key)] = relation_key(key)
	}
	batch := query_relation_batch[U](mut conn, converted, primary, mode, paths, $zero(U))!
	return regroup_relation_batch(batch, originals)
}

fn query_relation_one_optional_batch[U](mut conn Connection, keys []Primitive, mode RelationLoadMode, paths [][]string, _ ?U) !RelationBatch[U] {
	return query_relation_one_batch[U](mut conn, keys, mode, paths, $zero(U))!
}

// load_relations loads the requested relationships of all rows, one batched
// query per relationship and level instead of one query per row.
fn load_relations[T](mut rows []T, raw_rows [][]Primitive, qb &QueryBuilder[T], mode RelationLoadMode, paths [][]string) ! {
	if rows.len == 0 || raw_rows.len == 0 {
		return
	}
	mut conn := qb.conn
	$for field in T.fields {
		$if field.unaliased_typ is time.Time || field.unaliased_typ is ?time.Time {
		} $else $if field.is_array || field.is_struct {
			field_type_name := typeof(field).name
			if relation_should_load(mode, paths, field.name) {
				child_paths := include_child_paths(paths, field.name)
				$if field.unaliased_typ is $array {
					fkey := orm_field_fkey(field.attrs)
					if fkey.len > 0 {
						mut values := []Primitive{cap: raw_rows.len}
						for raw_row in raw_rows {
							values << qb.selected_primary_value(raw_row) or {
								Primitive(Null{})
							}
						}
						keys := distinct_relation_keys(values)
						batch := query_relation_array_batch(mut conn, keys, fkey, mode,
							child_paths, rows[0].$(field.name))!
						for i, raw_row in raw_rows {
							key := qb.selected_primary_value(raw_row) or {
								Primitive(Null{})
							}
							if group := batch.grouped[relation_key(key)] {
								rows[i].$(field.name) = group
							}
						}
					}
				} $else $if field.typ is $option {
					$if field.is_array {
						fkey := orm_field_fkey(field.attrs)
						if fkey.len > 0 {
							mut values := []Primitive{cap: raw_rows.len}
							for raw_row in raw_rows {
								values << qb.selected_primary_value(raw_row) or {
									Primitive(Null{})
								}
							}
							keys := distinct_relation_keys(values)
							batch := query_relation_optional_array_batch(mut conn, keys, fkey,
								mode, child_paths, rows[0].$(field.name))!
							for i, raw_row in raw_rows {
								key := qb.selected_primary_value(raw_row) or {
									Primitive(Null{})
								}
								if group := batch.grouped[relation_key(key)] {
									rows[i].$(field.name) = group
								}
							}
						}
					}
					if !field.is_array && field.is_struct && !orm_type_name_is_time(field_type_name) {
						mm := qb.meta.filter(it.name == field.name)
						if mm.len != 0 {
							index := qb.config.fields.index(sql_field_name(mm[0]))
							if index >= 0 {
								keys := relation_lookup_keys(raw_rows, index)
								batch := query_relation_one_optional_batch(mut conn, keys,
									mode, child_paths, rows[0].$(field.name))!
								for i, raw_row in raw_rows {
									if value := relation_lookup_key(raw_row, index) {
										if group := batch.grouped[relation_key(value)] {
											if group.len > 0 {
												rows[i].$(field.name) = group[0]
											}
										}
									}
								}
							}
						}
					}
				} $else $if field.unaliased_typ is $struct {
					if !orm_type_name_is_time(field_type_name) {
						mm := qb.meta.filter(it.name == field.name)
						if mm.len != 0 {
							index := qb.config.fields.index(sql_field_name(mm[0]))
							if index >= 0 {
								if joined := preload_offset(qb.config.preloads, field.name) {
									start := qb.config.fields.len + joined.offset
									end := start + joined.fields.len
									mut children := [rows[0].$(field.name)]
									children.clear()
									mut child_rows := [raw_rows[0][start..end]]
									child_rows.clear()
									mut indexes := []int{}
									for i, raw_row in raw_rows {
										if relation_lookup_key(raw_row, index) != none {
											children << rows[i].$(field.name)
											child_rows << raw_row[start..end]
											indexes << i
										}
									}
									if children.len > 0 {
										load_joined_relations(mut children, child_rows, qb.conn,
											joined.fields, mode, child_paths)!
										for j, row_index in indexes {
											rows[row_index].$(field.name) = children[j]
										}
									}
								} else {
									keys := relation_lookup_keys(raw_rows, index)
									batch := query_relation_one_batch(mut conn, keys, mode,
										child_paths, rows[0].$(field.name))!
									for i, raw_row in raw_rows {
										if value := relation_lookup_key(raw_row, index) {
											if group := batch.grouped[relation_key(value)] {
												if group.len > 0 {
													rows[i].$(field.name) = group[0]
												}
											}
										}
									}
								}
							}
						}
					}
				}
			}
		}
	}
}

// orm_type_has_child_relations reports whether `T` has array relation fields (`@[fkey]`).
fn orm_type_has_child_relations[T]() bool {
	$for field in T.fields {
		$if field.unaliased_typ is $array {
			if orm_field_fkey(field.attrs).len > 0 {
				return true
			}
		} $else $if field.typ is $option {
			if orm_type_name_is_optional_array(typeof(field).name)
				&& orm_field_fkey(field.attrs).len > 0 {
				return true
			}
		}
	}
	return false
}

fn insert_relation_one[U](mut conn Connection, value U, initialized_fields []string) !Primitive {
	mut qb := new_query_internal[U](conn)
	return qb.insert_value_with_fields(value, initialized_fields)!
}

fn insert_optional_relation_one[U](mut conn Connection, value ?U, initialized_fields []string) !Primitive {
	$if U is time.Time {
		return Primitive(Null{})
	} $else $if U is $struct {
		if sub := value {
			return insert_relation_one[U](mut conn, sub, initialized_fields)!
		}
	}
	return Primitive(Null{})
}

fn insert_relation_array[U](mut conn Connection, values []U, key Primitive, fkey string) ! {
	if values.len == 0 {
		return
	}
	field_key := primitive_for_field[U](key, fkey)
	mut children := []U{cap: values.len}
	for value in values {
		mut child := value
		set_field_from_primitive[U](mut child, fkey, field_key)
		children << child
	}
	// insert_many_values batches the children into one INSERT when they have no
	// serial/default fields that need per-row handling, and falls back per row otherwise.
	mut qb := new_query_internal[U](conn)
	_ = qb.insert_many_values(children)!
}

fn insert_optional_relation_array_values[U](mut conn Connection, values ?[]U, key Primitive, fkey string) ! {
	if items := values {
		insert_relation_array[U](mut conn, items, key, fkey)!
	}
}

fn insert_optional_relation_array[U](mut conn Connection, values ?U, key Primitive, fkey string) ! {
	$if U is $array {
		insert_optional_relation_array_values(mut conn, values, key, fkey)!
	}
}

fn (qb &QueryBuilder[T]) fill_insert_data_with_fields(value T, initialized_fields []string) !QueryData {
	mut data := fill_data_with_struct[T](value, qb.meta)
	mut conn := qb.conn
	$for field in T.fields {
		field_type_name := typeof(field).name
		$if field.unaliased_typ is time.Time {
		} $else $if field.unaliased_typ is ?time.Time {
		} $else $if field.typ is $option {
			if orm_relation_field_enabled(field.name, initialized_fields) && field.is_struct
				&& !orm_type_name_is_time(field_type_name) {
				index := data.fields.index(qb.v_sql_field_name(field.name))
				if index >= 0 && index < data.data.len {
					data.data[index] = insert_optional_relation_one(mut conn, value.$(field.name),
						[]string{})!
				}
			}
		} $else $if field.unaliased_typ is $struct {
			if orm_relation_field_enabled(field.name, initialized_fields)
				&& !orm_type_name_is_time(field_type_name) {
				index := data.fields.index(qb.v_sql_field_name(field.name))
				if index >= 0 && index < data.data.len {
					data.data[index] = insert_relation_one(mut conn, value.$(field.name),
						[]string{})!
				}
			}
		}
	}
	return data
}

fn (qb &QueryBuilder[T]) insert_child_relations(value T, key Primitive, initialized_fields []string) ! {
	mut conn := qb.conn
	$for field in T.fields {
		$if field.unaliased_typ is $array {
			if orm_relation_field_enabled(field.name, initialized_fields) {
				fkey := orm_field_fkey(field.attrs)
				if fkey.len > 0 {
					insert_relation_array(mut conn, value.$(field.name), key, fkey)!
				}
			}
		} $else $if field.typ is $option {
			if orm_type_name_is_optional_array(typeof(field).name)
				&& orm_relation_field_enabled(field.name, initialized_fields) {
				fkey := orm_field_fkey(field.attrs)
				if fkey.len > 0 {
					insert_optional_relation_array(mut conn, value.$(field.name), key, fkey)!
				}
			}
		}
	}
}

fn (qb_ &QueryBuilder[T]) insert_value_with_fields(value T, initialized_fields []string) !Primitive {
	mut qb := unsafe { qb_ }
	qb.prepare()!
	mut conn := qb.conn
	if conn is TransactionalConnection && can_begin_insert_transaction(conn) {
		mut tx_conn := conn as TransactionalConnection
		// The parent row and all child rows share one transaction: a failing
		// child cannot leave an orphan parent behind, and the whole tree pays
		// for one commit instead of one per statement.
		// A `Tx` is not a `TransactionalConnection`, so an insert that already
		// runs inside `sql tx { ... }` keeps using the caller's transaction.
		mut tx := begin(mut tx_conn)!
		original_conn := qb.conn
		qb.conn = tx
		key := qb.insert_value_with_fields_unwrapped(value, initialized_fields) or {
			qb.conn = original_conn
			tx.rollback() or {}
			return err
		}
		qb.conn = original_conn
		tx.commit() or {
			commit_err := err
			if tx.is_active() {
				tx.rollback() or {}
			}
			return commit_err
		}
		return key
	}
	return qb.insert_value_with_fields_unwrapped(value, initialized_fields)!
}

// can_begin_insert_transaction reports whether an insert may open its own transaction
// on `conn`: only when the driver reports that no transaction is open. A transaction
// opened with the driver's own API (`db.begin()`, `exec('BEGIN')`) must not get a nested
// BEGIN: SQLite rejects it, PostgreSQL and MySQL would commit the outer transaction early.
fn can_begin_insert_transaction(conn Connection) bool {
	if conn is TransactionStateConnection {
		return !conn.orm_in_transaction()
	}
	return false
}

// insert_value_with_fields_unwrapped inserts a parent row and its child rows
// without opening a transaction of its own.
fn (qb_ &QueryBuilder[T]) insert_value_with_fields_unwrapped(value T, initialized_fields []string) !Primitive {
	mut qb := unsafe { qb_ }
	data := qb.fill_insert_data_with_fields(value, initialized_fields)!
	qb.conn.insert(qb.config.table, data)!
	key := qb.inserted_primary_value(value, data)
	qb.insert_child_relations(value, key, initialized_fields)!
	return key
}

fn (qb_ &QueryBuilder[T]) insert_value_with_sql_fields(value T, initialized_fields []string) !Primitive {
	mut qb := unsafe { qb_ }
	qb.prepare()!
	data := filter_sql_insert_default_fields(qb.fill_insert_data_with_fields(value,
		initialized_fields)!, qb.meta, initialized_fields)
	qb.conn.insert(qb.config.table, data)!
	key := qb.inserted_primary_value(value, data)
	qb.insert_child_relations(value, key, initialized_fields)!
	return key
}

fn append_field_value_data[V](mut qb QueryData, sql_f TableField, value V) {
	if sql_f.is_arr {
		return
	}
	sql_f_name := sql_field_name(sql_f)
	sql_f_type := sql_field_type(sql_f)

	if sql_f_type == serial {
		// `serial` should be auto field
		qb.auto_fields << qb.fields.len
	}
	qb.fields << sql_f_name

	$if V is bool {
		qb.data << bool_to_primitive(bool(value))
	} $else $if V is ?bool {
		if v := value {
			qb.data << bool_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is f32 {
		qb.data << f32_to_primitive(f32(value))
	} $else $if V is ?f32 {
		if v := value {
			qb.data << f32_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is f64 {
		qb.data << f64_to_primitive(f64(value))
	} $else $if V is ?f64 {
		if v := value {
			qb.data << f64_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is i8 {
		qb.data << i8_to_primitive(i8(value))
	} $else $if V is ?i8 {
		if v := value {
			qb.data << i8_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is i16 {
		qb.data << i16_to_primitive(i16(value))
	} $else $if V is ?i16 {
		if v := value {
			qb.data << i16_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is int {
		qb.data << int_to_primitive(int(value))
	} $else $if V is ?int {
		if v := value {
			qb.data << int_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is i64 {
		qb.data << i64_to_primitive(i64(value))
	} $else $if V is ?i64 {
		if v := value {
			qb.data << i64_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is u8 {
		qb.data << u8_to_primitive(u8(value))
	} $else $if V is ?u8 {
		if v := value {
			qb.data << u8_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is u16 {
		qb.data << u16_to_primitive(u16(value))
	} $else $if V is ?u16 {
		if v := value {
			qb.data << u16_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is u32 {
		qb.data << u32_to_primitive(u32(value))
	} $else $if V is ?u32 {
		if v := value {
			qb.data << u32_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is u64 {
		qb.data << u64_to_primitive(u64(value))
	} $else $if V is ?u64 {
		if v := value {
			qb.data << u64_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is string {
		qb.data << string_to_primitive(string(value))
	} $else $if V is ?string {
		if v := value {
			qb.data << string_to_primitive(v)
		} else {
			qb.data << null_primitive
		}
	} $else $if V is time.Time {
		if sql_f_type == type_string {
			qb.data << string_to_primitive(value.format_ss())
		} else {
			qb.data << time_to_primitive(value)
		}
	} $else $if V is ?time.Time {
		if sql_f_type == type_string {
			if b_ := value {
				qb.data << Primitive(b_.format_ss())
			} else {
				qb.data << null_primitive
			}
		} else {
			if v := value {
				qb.data << time_to_primitive(v)
			} else {
				qb.data << null_primitive
			}
		}
	} $else $if V is $enum {
		qb.data << i64_to_primitive(i64(value))
	} $else {
		qb.data << null_primitive
	}
}

fn fill_data_with_struct[T](value T, meta []TableField) QueryData {
	mut qb := QueryData{}
	$for field in T.fields {
		$if field.is_embed {
			$for sub in field.typ.fields {
				sql_fields := meta.filter(it.name == '${field.name}.${sub.name}')
				if sql_fields.len == 1 {
					sql_f := sql_fields[0]
					if !sql_f.is_arr {
						sql_f_name := sql_field_name(sql_f)
						sql_f_type := sql_field_type(sql_f)

						if sql_f_type == serial {
							// `serial` should be auto field
							qb.auto_fields << qb.fields.len
						}
						qb.fields << sql_f_name

						$if sub.unaliased_typ is bool {
							qb.data << bool_to_primitive(bool(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?bool {
							qb.data << option_bool_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is f32 {
							qb.data << f32_to_primitive(f32(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?f32 {
							qb.data << option_f32_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is f64 {
							qb.data << f64_to_primitive(f64(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?f64 {
							qb.data << option_f64_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is i8 {
							qb.data << i8_to_primitive(i8(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?i8 {
							qb.data << option_i8_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is i16 {
							qb.data << i16_to_primitive(i16(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?i16 {
							qb.data << option_i16_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is int {
							qb.data << int_to_primitive(int(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?int {
							qb.data << option_int_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is i64 {
							qb.data << i64_to_primitive(i64(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?i64 {
							qb.data << option_i64_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is u8 {
							qb.data << u8_to_primitive(u8(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?u8 {
							qb.data << option_u8_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is u16 {
							qb.data << u16_to_primitive(u16(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?u16 {
							qb.data << option_u16_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is u32 {
							qb.data << u32_to_primitive(u32(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?u32 {
							qb.data << option_u32_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is u64 {
							qb.data << u64_to_primitive(u64(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?u64 {
							qb.data << option_u64_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is string {
							qb.data << string_to_primitive(string(value.$(field.name).$(sub.name)))
						} $else $if sub.unaliased_typ is ?string {
							qb.data << option_string_to_primitive(value.$(field.name).$(sub.name))
						} $else $if sub.unaliased_typ is time.Time {
							if sql_f_type == type_string {
								qb.data << string_to_primitive(value.$(field.name).$(sub.name).format_ss())
							} else {
								qb.data << time_to_primitive(value.$(field.name).$(sub.name))
							}
						} $else $if sub.unaliased_typ is ?time.Time {
							if sql_f_type == type_string {
								b := value.$(field.name).$(sub.name)
								if b_ := b {
									qb.data << Primitive(b_.format_ss())
								} else {
									qb.data << null_primitive
								}
							} else {
								qb.data << option_time_to_primitive(value.$(field.name).$(sub.name))
							}
						} $else $if sub.unaliased_typ is $enum {
							qb.data << i64_to_primitive(i64(value.$(field.name).$(sub.name)))
						} $else {
							qb.data << null_primitive
						}
					}
				}
			}
		} $else {
			sql_fields := meta.filter(it.name == field.name)
			if sql_fields.len == 1 {
				append_field_value_data(mut qb, sql_fields[0], value.$(field.name))
			}
		}
	}
	return qb
}

// update updates records, rejecting assignments to immutable fields.
pub fn (qb_ &QueryBuilder[T]) update() !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	if qb.data.fields.len == 0 {
		return error('${@FN}(): `update` need at least one `set` clause')
	}
	validate_update_fields[T](qb.meta, qb.data.fields)!
	qb.conn.update(qb.config.table, qb.data, qb.where)!
	return qb
}

// update_many updates multiple records by a key field, using batch CASE WHEN for efficiency.
// key_field is the column used to match rows (e.g. 'id').
// field_names selects columns to update; immutable fields are rejected.
// If empty, all mapped fields except key_field and immutable fields are updated.
pub fn update_many[T](mut conn Connection, values []T, key_field string, field_names ...string) ! {
	if values.len == 0 {
		return error('${@FN}(): need at least one record')
	}
	mut qb := new_query_internal[T](conn)
	key_name := qb.v_sql_field_name(key_field)
	selected_fields := field_names.map(qb.v_sql_field_name(it))
	validate_update_fields[T](qb.meta, selected_fields)!

	// Build the field list from the first value
	first := fill_data_with_struct[T](values[0], qb.meta)
	mut key_index := -1
	mut value_fields := []string{}
	mut value_indexes := []int{}

	for i, field in first.fields {
		if field == key_name {
			key_index = i
		} else if (selected_fields.len == 0 || field in selected_fields)
			&& orm_immutable_field(qb.meta, field) == none {
			value_fields << field
			value_indexes << i
		}
	}

	if key_index < 0 {
		return error('${@FN}(): key field `${key_field}` not found in table `${qb.config.table.name}`')
	}

	if value_fields.len == 0 {
		return error('${@FN}(): no updatable fields found for table `${qb.config.table.name}`')
	}

	mut update_data := QueryData{
		fields:     value_fields
		batch_rows: values.len
		batch_key:  key_name
	}

	// Build data: per value_field, per row: [key_value, value_field_value]
	rows := values.map(fill_data_with_struct[T](it, qb.meta))

	for fj in value_indexes {
		for row in rows {
			if key_index < row.data.len {
				update_data.data << row.data[key_index]
			}
			if fj < row.data.len {
				update_data.data << row.data[fj]
			}
		}
	}

	// Build WHERE clause using IN
	mut key_values := []Primitive{}
	for row in rows {
		if key_index < row.data.len {
			key_values << row.data[key_index]
		}
	}

	mut where_data := QueryData{
		fields: [key_name]
		data:   [Primitive(key_values)]
		kinds:  [.in]
	}

	conn.update(qb.config.table, update_data, where_data)!
}

// delete delete record(s) in the database
pub fn (qb_ &QueryBuilder[T]) delete() !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.prepare()!
	qb.conn.delete(qb.config.table, qb.where)!
	return qb
}

// create create a table
pub fn (qb_ &QueryBuilder[T]) create() !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.conn.create(qb.config.table, qb.meta)!
	return qb
}

// drop drop a table
pub fn (qb_ &QueryBuilder[T]) drop() !&QueryBuilder[T] {
	mut qb := unsafe { qb_ }
	defer {
		qb.reset()
	}
	qb.conn.drop(qb.config.table)!
	return qb
}

// last_id returns the last inserted id of the db
pub fn (qb_ &QueryBuilder[T]) last_id() int {
	mut qb := unsafe { qb_ }
	qb.reset()
	return qb.conn.last_id()
}

fn relation_field_name[T](name string) string {
	$for field in T.fields {
		if field.name == name {
			return name
		}
	}
	$for field in T.fields {
		if orm_field_sql_name(field.attrs, field.name) == name {
			return field.name
		}
	}
	return name
}

fn relation_should_load(mode RelationLoadMode, paths [][]string, field string) bool {
	return mode == .implicit || paths.any(it.len > 0 && it[0] == field)
}

fn include_child_paths(paths [][]string, field string) [][]string {
	mut children := [][]string{}
	for path in paths {
		if path.len > 1 && path[0] == field {
			children << path[1..]
		}
	}
	return children
}

fn canonical_include_path[T](path []string) ![]string {
	if path.len == 0 {
		return []string{}
	}
	meta := struct_meta[T]()
	table := table_from_struct[T](meta)
	relation := relation_field_name[T](path[0])
	if !meta.any(it.name == relation) {
		return error('include: field `${path[0]}` does not exist on `${table.name}`')
	}
	empty := $zero(T)
	$for field in T.fields {
		if field.name == relation && !field.is_embed {
			mut children := []string{}
			field_type_name := typeof(field).name
			$if field.unaliased_typ is $array {
				fkey := orm_field_fkey(field.attrs)
				if fkey.len == 0 {
					return error('include: field `${relation}` is not a `@[fkey]` relationship')
				}
				_ := find_save_primary_field_name(meta) or {
					return error('include: table `${table.name}` requires a `@[primary]` or `id` field')
				}
				children = canonical_include_array(path[1..], fkey, empty.$(field.name))!
			} $else $if field.typ is $option {
				if orm_type_name_is_optional_array(field_type_name) {
					fkey := orm_field_fkey(field.attrs)
					if fkey.len == 0 {
						return error('include: field `${relation}` is not a `@[fkey]` relationship')
					}
					_ := find_save_primary_field_name(meta) or {
						return error('include: table `${table.name}` requires a `@[primary]` or `id` field')
					}
					children = canonical_include_optional(path[1..], fkey, empty.$(field.name))!
				} else if field.is_struct && !orm_type_name_is_time(field_type_name) {
					children = canonical_include_optional(path[1..], '', empty.$(field.name))!
				} else {
					return error('include: field `${relation}` is not a relationship')
				}
			} $else $if field.unaliased_typ is time.Time {
				return error('include: field `${relation}` is not a relationship')
			} $else $if field.unaliased_typ is $struct {
				children = canonical_include_one(path[1..], empty.$(field.name))!
			} $else {
				return error('include: field `${relation}` is not a `@[fkey]` relationship')
			}
			mut result := [relation]
			result << children
			return result
		}
	}
	return error('include: field `${path[0]}` is not a relationship')
}

fn canonical_include_array[U](path []string, fkey string, _ []U) ![]string {
	meta := struct_meta[U]()
	if !meta.any((it.name == fkey || sql_field_name(it) == fkey) && !it.is_arr) {
		return error('include: foreign key `${fkey}` does not exist on `${table_from_struct[U](meta).name}`')
	}
	return canonical_include_path[U](path)
}

fn canonical_include_one[U](path []string, _ U) ![]string {
	meta := struct_meta[U]()
	_ := find_save_primary_field_name(meta) or {
		return error('include: table `${table_from_struct[U](meta).name}` requires a `@[primary]` or `id` field')
	}
	return canonical_include_path[U](path)
}

fn canonical_include_optional[U](path []string, fkey string, _ ?U) ![]string {
	$if U is $array {
		return canonical_include_array(path, fkey, $zero(U))
	} $else $if U is $struct {
		return canonical_include_one(path, $zero(U))
	}
	return error('include: invalid optional relationship')
}

// Fetch lookup keys omitted by select without exposing them as selected scalar fields.
fn (qb_ &QueryBuilder[T]) ensure_keys_for_includes() ! {
	mut qb := unsafe { qb_ }
	ensure_keys_for_includes_state(qb.include_paths, qb.meta, mut qb.config, mut qb.hydration_fields)!
}

// ensure_keys_for_includes_state is shared by all models; it only touches runtime state.
fn ensure_keys_for_includes_state(include_paths [][]string, meta []TableField, mut config SelectConfig, mut hydration_fields []string) ! {
	if include_paths.len == 0 || config.fields.len == 0 {
		return
	}
	for path in include_paths {
		for field in meta {
			if field.name != path[0] {
				continue
			}
			key := if field.is_arr {
				find_save_primary_field_name(meta) or {
					return error('include: missing primary key')
				}
			} else {
				sql_field_name(field)
			}
			if key in config.fields {
				continue
			}
			if config.has_distinct {
				return error('include with `distinct` requires selecting the relationship key `${key}`')
			}
			config.fields << key
			hydration_fields << key
		}
	}
}
