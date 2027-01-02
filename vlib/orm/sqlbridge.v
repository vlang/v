module orm

// PlanConnection is an optional extension of Connection for drivers that can
// execute a full SqlQuery plan (subqueries, CTEs, set operations, grouping).
// Connection itself is unchanged, so third-party drivers keep compiling.
pub interface PlanConnection {
mut:
	select_plan(config SelectConfig, plan &SqlQuery) ![][]Primitive
}

// orm_select_gen_plan renders a plan and returns the bind parameters in SQL
// order, wrapped in a QueryData that drivers can pass to their existing binder.
pub fn orm_select_gen_plan(dialect SQLDialect, q string, num bool, qm string, start_pos int, plan &SqlQuery) (string, QueryData) {
	sql, params := render_sql_query(dialect, q, num, qm, start_pos, plan)
	return sql, QueryData{ data: params }
}

// apply_tenant_filter_to_plan returns the plan to render for this execution.
// A single Table cannot describe the tenant policy of nested sources.
pub fn apply_tenant_filter_to_plan(table Table, plan &SqlQuery) !&SqlQuery {
	if !tenant_filter_state.enabled || !tenant_filter_state.has_current_tenant {
		return plan
	}
	if plan_has_multiple_sources(plan) {
		return error('orm: tenant filtering requires a single-table SQL plan')
	}
	tenant_field := table_tenant_filter_field_name(table)
	if table_ignores_tenant_filter(table) || tenant_field == '' {
		return plan
	}
	tenant_pred := sql_predicate(tenant_field, .eq, tenant_filter_state.current_tenant)
	mut filtered := &SqlQuery{
		...plan
		where: tenant_pred
	}
	if where := plan.where {
		filtered.where = sql_and(where, tenant_pred)
	}
	return filtered
}

fn plan_has_multiple_sources(plan &SqlQuery) bool {
	if plan.from.query != none || plan.joins.len > 0 || plan.ctes.len > 0 || plan.set_ops.len > 0 {
		return true
	}
	for item in plan.items {
		if expr_has_query(item.expr) {
			return true
		}
	}
	for expr in plan.group_by {
		if expr_has_query(expr) {
			return true
		}
	}
	return expr_has_query(plan.where) || expr_has_query(plan.having)
}

fn expr_has_query(expr ?SqlExpr) bool {
	if e := expr {
		if e.query != none {
			return true
		}
		for child in e.children {
			if expr_has_query(child) {
				return true
			}
		}
	}
	return false
}

// new_sql_query_heap allocates a plan on the heap so the compiler can chain
// method calls on it when lowering `sql db { ... }` blocks.
pub fn new_sql_query_heap(table string) &SqlQuery {
	return &SqlQuery{
		table:  table
		from:   SqlFromItem{ table: table }
		limit:  -1
		offset: -1
	}
}

pub fn (mut q SqlQuery) item(field string) &SqlQuery {
	q.items << SqlSelectItem{ field: field }
	return q
}

pub fn (mut q SqlQuery) star() &SqlQuery {
	q.items << SqlSelectItem{ star: true }
	return q
}

pub fn (mut q SqlQuery) where_expr(expr SqlExpr) &SqlQuery {
	q.where = expr
	return q
}

pub fn (mut q SqlQuery) group(expr SqlExpr) &SqlQuery {
	q.group_by << expr
	return q
}

pub fn (mut q SqlQuery) having_expr(expr SqlExpr) &SqlQuery {
	q.having = expr
	return q
}

// order appends an ORDER BY expression that is emitted verbatim into the SQL.
// Only pass trusted, developer-authored SQL text (e.g. a fixed column name or
// expression); never pass untrusted request data here.
pub fn (mut q SqlQuery) order(expr string, desc bool) &SqlQuery {
	q.order_by << SqlOrderItem{ expr: expr, desc: desc }
	return q
}

pub fn (mut q SqlQuery) take(n int) &SqlQuery {
	q.limit = n
	return q
}

pub fn (mut q SqlQuery) skip(n int) &SqlQuery {
	q.offset = n
	return q
}

pub fn (mut q SqlQuery) distinct_rows() &SqlQuery {
	q.distinct = true
	return q
}

// count_only wraps the query in SELECT count(*) when it is rendered.
pub fn (mut q SqlQuery) count_only() &SqlQuery {
	q.count_rows = true
	return q
}

pub fn (mut q SqlQuery) with_cte(name string, sub &SqlQuery) &SqlQuery {
	q.ctes << SqlCTE{ name: name, query: sub }
	return q
}

pub fn (mut q SqlQuery) union(sub &SqlQuery, all bool) &SqlQuery {
	kind := if all { SqlSetOpKind.union_all } else { SqlSetOpKind.union }
	q.set_ops << SqlSetOp{ kind: kind, query: sub }
	return q
}

pub fn (mut q SqlQuery) intersect(sub &SqlQuery) &SqlQuery {
	q.set_ops << SqlSetOp{ kind: .intersect, query: sub }
	return q
}

pub fn (mut q SqlQuery) except(sub &SqlQuery) &SqlQuery {
	q.set_ops << SqlSetOp{ kind: .except, query: sub }
	return q
}

// sql_from_query builds a derived-table FROM item from a subquery plan.
pub fn sql_from_query(sub &SqlQuery, alias string) SqlFromItem {
	return SqlFromItem{ query: sub, alias: alias }
}

pub fn (mut q SqlQuery) join_from(kind SqlJoinKind, from SqlFromItem, on SqlExpr) &SqlQuery {
	q.joins << SqlJoin{ kind: kind, from: from, on: on }
	return q
}

// sql_query_from_select converts a legacy SelectConfig/QueryData pair into a
// plan, preserving explicit joins and aggregate projections.
pub fn sql_query_from_select(cfg SelectConfig, where QueryData, data QueryData) SqlQuery {
	mut q := new_sql_query(cfg.table.name)
	q.distinct = cfg.has_distinct
	if cfg.aggregate_kind != .none {
		q.items << SqlSelectItem{ aggregate_kind: cfg.aggregate_kind, field: cfg.aggregate_field }
	} else {
		for i, field in cfg.fields {
			mut item := SqlSelectItem{ field: field }
			if i < cfg.select_exprs.len && cfg.select_exprs[i] != '' && cfg.select_exprs[i] != field {
				expr := cfg.select_exprs[i]
				if expr.contains(table_qualified_field_separator) {
					item.field = expr
				} else {
					item.expr = sql_raw(expr)
					item.field = ''
				}
			}
			q.items << item
		}
	}
	for join in cfg.joins {
		kind := match join.kind {
			.inner { SqlJoinKind.inner }
			.left { SqlJoinKind.left }
			.right { SqlJoinKind.right }
			.full_outer { SqlJoinKind.full }
		}
		left_table := if join.on_left_table == '' { cfg.table.name } else { join.on_left_table }
		left := table_qualified_field(left_table, join.on_left_col)
		right := table_qualified_field(join.table.name, join.on_right_col)
		q.join_from(kind, SqlFromItem{ table: join.table.name }, sql_field_eq(left, right))
	}
	if cfg.has_where {
		q.where = sql_expr_from_data(where)
	}
	if cfg.has_order {
		is_function := cfg.order.contains('(')
		normalized := if is_function {
			cfg.order
		} else if cfg.preloads.len > 0 && !cfg.order.contains('.')
			&& !cfg.order.contains(table_qualified_field_separator) {
			table_qualified_field(cfg.table.name, cfg.order)
		} else if cfg.order.contains('.') || cfg.order.contains(table_qualified_field_separator) {
			cfg.order
		} else {
			render_qname(cfg.order, '"')
		}
		q.order_by << SqlOrderItem{
			expr:   normalized
			desc:   cfg.order_type == .desc
			column: if is_function { '' } else { normalized }
		}
	}
	// LIMIT/OFFSET values live in data.data after the where params in the
	// legacy representation.
	mut idx := 0
	if cfg.has_limit && idx < data.data.len {
		q.limit = primitive_int(data.data[idx])
		idx++
	}
	if cfg.has_offset && idx < data.data.len {
		q.offset = primitive_int(data.data[idx])
	}
	return q
}

fn primitive_int(p Primitive) int {
	return match p {
		int { p }
		i64 { int(p) }
		u64 { int(p) }
		else { 0 }
	}
}

// Each parenthesized expression is a disjunction of AND groups.
struct SqlFilterGroup {
mut:
	terms        []SqlExpr
	alternatives []SqlExpr
}

fn filter_terms(terms []SqlExpr) SqlExpr {
	if terms.len == 1 {
		return terms[0]
	}
	return SqlExpr{ kind: .and, children: terms }
}

fn (mut group SqlFilterGroup) finish() SqlExpr {
	last := filter_terms(group.terms)
	if group.alternatives.len == 0 {
		return last
	}
	group.alternatives << last
	return SqlExpr{ kind: .or, children: group.alternatives }
}

// sql_values_from_primitive converts any array-shaped Primitive into the value
// list used by `IN` / `NOT IN`, including empty arrays.
fn sql_values_from_primitive(value Primitive) ![]Primitive {
	if primitive_array_len(value) == 0 {
		return []Primitive{}
	}
	return primitive_to_values_list(value)
}

// sql_expr_from_data converts legacy conditions to a plan with SQL operator precedence.
pub fn sql_expr_from_data(d QueryData) SqlExpr {
	mut starts := []int{len: d.fields.len}
	mut ends := []int{len: d.fields.len}
	for span in d.parentheses {
		if span.len == 2 && span[0] >= 0 && span[0] < span[1] && span[1] < d.fields.len {
			starts[span[0]]++
			ends[span[1]]++
		}
	}
	mut parents := []SqlFilterGroup{}
	mut group := SqlFilterGroup{}
	mut data_idx := 0
	for i, field in d.fields {
		for _ in 0 .. starts[i] {
			parents << group
			group = SqlFilterGroup{}
		}
		op := if i < d.kinds.len { d.kinds[i] } else { .eq }
		mut value := Primitive(Null{})
		if !op.is_unary() && data_idx < d.data.len {
			value = d.data[data_idx]
			data_idx++
		}
		if op in [.in, .not_in]! && primitive_is_array(value) {
			values := sql_values_from_primitive(value) or { []Primitive{} }
			list := sql_in_values(field, values)
			group.terms << if op == .not_in { sql_not(list) } else { list }
		} else {
			group.terms << sql_predicate(field, op, value)
		}
		for _ in 0 .. ends[i] {
			child := group.finish()
			group = parents.pop()
			group.terms << child
		}
		if i + 1 < d.fields.len && i < d.is_and.len && !d.is_and[i] {
			group.alternatives << filter_terms(group.terms)
			group.terms = []
		}
	}
	return group.finish()
}
