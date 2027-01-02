module orm

// The full-SQL renderer turns a SqlQuery into SQL text for a dialect and,
// crucially, returns the bind parameters in the exact order they appear in the
// generated SQL. Recursive constructs (subqueries, CTEs, derived tables) share
// one placeholder counter, so numbered dialects stay correct at every level.

struct RowRenderState {
mut:
	position int
	params   []Primitive
}

fn quote_sql_ident(name string, q string) string {
	// SQL standard identifier quoting: an embedded quote is escaped by doubling it.
	return '${q}${name.replace(q, q + q)}${q}'
}

fn render_qname(name string, q string) string {
	if name.contains(table_qualified_field_separator) {
		return gen_qualified_field(name, q)
	}
	// The common case is a plain identifier with no qualification; avoid the
	// split + join allocations (same output as the dotted path for one part).
	if !name.contains('.') {
		return quote_sql_ident(name, q)
	}
	// Two-part qualified names (alias.field) are the common dotted case in
	// subqueries and joins; avoid the split + join allocations for them.
	if dot := name.index('.') {
		if !name[dot + 1..].contains('.') {
			return '${quote_sql_ident(name[..dot], q)}.${quote_sql_ident(name[dot + 1..], q)}'
		}
	}
	mut parts := name.split('.')
	for i, part in parts {
		parts[i] = quote_sql_ident(part, q)
	}
	return parts.join('.')
}

fn render_placeholder(num bool, qm string, mut c RowRenderState) string {
	if num {
		marker := '${qm}${c.position}'
		c.position++
		return marker
	}
	return qm
}

fn render_bind(value Primitive, num bool, qm string, mut c RowRenderState) string {
	marker := render_placeholder(num, qm, mut c)
	c.params << value
	return marker
}

fn render_expr(dialect SQLDialect, q string, num bool, qm string, mut c RowRenderState, e SqlExpr) string {
	match e.kind {
		.raw {
			return e.text
		}
		.predicate {
			field := render_qname(e.field, q)
			if e.op.is_unary() {
				return '${field} ${e.op.to_str()}'
			}
			marker := render_bind(e.value, num, qm, mut c)
			return '${field} ${e.op.to_str()} ${marker}'
		}
		.and, .or {
			if e.children.len == 0 {
				return '1 = 1'
			}
			joiner := if e.kind == .and { ' AND ' } else { ' OR ' }
			mut parts := []string{cap: e.children.len}
			for child in e.children {
				parts << render_expr(dialect, q, num, qm, mut c, child)
			}
			return '(${parts.join(joiner)})'
		}
		.not {
			if e.children.len == 0 {
				return '1 = 1'
			}
			return 'NOT (${render_expr(dialect, q, num, qm, mut c, e.children[0])})'
		}
		.in_values {
			if e.values.len == 0 {
				return '1 = 0'
			}
			field := render_qname(e.field, q)
			mut markers := []string{cap: e.values.len}
			for value in e.values {
				markers << render_bind(value, num, qm, mut c)
			}
			return '${field} IN (${markers.join(', ')})'
		}
		.in_query, .not_in_query {
			field := render_qname(e.field, q)
			op := if e.kind == .in_query { 'IN' } else { 'NOT IN' }
			sub := e.query or { return '${field} ${op} (SELECT NULL)' }
			inner := render_query_inner(dialect, q, num, qm, mut c, sub)
			if dialect == .mysql && (sub.limit >= 0 || sub.offset >= 0) {
				// MySQL and MariaDB reject LIMIT in an IN subquery, but accept it in a
				// derived table.
				return '${field} ${op} (SELECT * FROM (${inner}) AS ${q}v_orm_in_subquery${q})'
			}
			return '${field} ${op} (${inner})'
		}
		.field_eq {
			return '${render_qname(e.field, q)} = ${render_qname(e.text, q)}'
		}
		.eq_query {
			field := render_qname(e.field, q)
			inner := if sub := e.query {
				render_query_inner(dialect, q, num, qm, mut c, sub)
			} else {
				'SELECT NULL'
			}
			return '${field} = (${inner})'
		}
		.exists {
			inner := if sub := e.query {
				render_query_inner(dialect, q, num, qm, mut c, sub)
			} else {
				'SELECT NULL'
			}
			return 'EXISTS (${inner})'
		}
		.scalar {
			inner := if sub := e.query {
				render_query_inner(dialect, q, num, qm, mut c, sub)
			} else {
				'SELECT NULL'
			}
			return '(${inner})'
		}
	}
	return '1 = 1'
}

// render_order_expr spells an ORDER BY expression for the dialect and quote
// character: MySQL and MariaDB have no `random()`, only `RAND()`.
fn render_order_expr(dialect SQLDialect, q string, item SqlOrderItem) string {
	if item.column != '' {
		return render_qname(item.column, q)
	}
	expr := item.expr
	if dialect == .mysql && expr.to_lower() == 'random()' {
		return 'RAND()'
	}
	return expr
}

fn render_from(dialect SQLDialect, q string, num bool, qm string, mut c RowRenderState, item SqlFromItem) string {
	if sub := item.query {
		base := '(${render_query_inner(dialect, q, num, qm, mut c, sub)})'
		if item.alias != '' {
			return '${base} ${render_qname(item.alias, q)}'
		}
		return base
	}
	return render_qname(item.table, q)
}

fn render_join_kind(kind SqlJoinKind) string {
	return match kind {
		.inner { 'INNER JOIN' }
		.left { 'LEFT JOIN' }
		.right { 'RIGHT JOIN' }
		.full { 'FULL OUTER JOIN' }
	}
}

fn render_limit_offset(dialect SQLDialect, num bool, qm string, mut c RowRenderState, query &SqlQuery) string {
	if query.limit < 0 && query.offset < 0 {
		return ''
	}
	// Standard SQL spells OFFSET before FETCH NEXT; the legacy dialects use
	// LIMIT/OFFSET. Bind order always follows the emitted marker order.
	if dialect == .vsql {
		offset_marker := if query.offset >= 0 {
			render_bind(query.offset, num, qm, mut c)
		} else {
			'0'
		}
		mut out := ' OFFSET ${offset_marker} ROWS'
		if query.limit >= 0 {
			out += ' FETCH FIRST ${render_bind(query.limit, num, qm, mut c)} ROWS ONLY'
		}
		return out
	}
	mut out := ''
	if query.limit >= 0 {
		out += ' LIMIT ${render_bind(query.limit, num, qm, mut c)}'
	}
	if query.offset >= 0 {
		if dialect == .mysql && query.limit < 0 {
			// MySQL has no OFFSET without LIMIT; its manual uses the largest u64 for "no limit".
			out += ' LIMIT 18446744073709551615'
		} else if dialect == .sqlite && query.limit < 0 {
			// SQLite requires LIMIT before OFFSET. A negative limit allows all rows.
			out += ' LIMIT -1'
		}
		out += ' OFFSET ${render_bind(query.offset, num, qm, mut c)}'
	}
	return out
}

fn render_query_inner(dialect SQLDialect, q string, num bool, qm string, mut c RowRenderState, query &SqlQuery) string {
	if query.count_rows {
		mut inner := *query
		inner.count_rows = false
		// A set operation compares the projected rows, including every column of *.
		if inner.items.len == 0 && !inner.distinct && inner.set_ops.len == 0 {
			inner.items = [SqlSelectItem{
				expr: sql_raw('1')
			}]
		}
		inner_sql := render_query_inner(dialect, q, num, qm, mut c, &inner)
		return 'SELECT count(*) FROM (${inner_sql}) AS ${render_qname('__orm_count', q)}'
	}
	mut out := ''
	if query.ctes.len > 0 {
		mut ctes := []string{cap: query.ctes.len}
		for cte in query.ctes {
			ctes << '${render_qname(cte.name, q)} AS (${render_query_inner(dialect, q, num, qm, mut c, cte.query)})'
		}
		out += 'WITH ${ctes.join(', ')} '
	}

	out += 'SELECT '
	if query.distinct {
		out += 'DISTINCT '
	}
	if query.items.len == 0 {
		out += '*'
	} else {
		mut items := []string{cap: query.items.len}
		for item in query.items {
			mut text := if item.aggregate_kind == .count {
				item.aggregate_kind.to_str()
			} else if item.aggregate_kind != .none {
				'${item.aggregate_kind.to_str()}(${gen_qualified_field(item.field, q)})'
			} else if item.star {
				'*'
			} else if expr := item.expr {
				render_expr(dialect, q, num, qm, mut c, expr)
			} else {
				render_qname(item.field, q)
			}
			if item.alias != '' {
				text += ' AS ${render_qname(item.alias, q)}'
			}
			items << text
		}
		out += items.join(', ')
	}

	from := if query.from.table == '' && query.from.query == none {
		render_qname(query.table, q)
	} else {
		render_from(dialect, q, num, qm, mut c, query.from)
	}
	out += ' FROM ${from}'

	for join in query.joins {
		out += ' ${render_join_kind(join.kind)} ${render_from(dialect, q, num, qm, mut c, join.from)}'
		if on := join.on {
			out += ' ON ${render_expr(dialect, q, num, qm, mut c, on)}'
		}
	}

	if where := query.where {
		out += ' WHERE ${render_expr(dialect, q, num, qm, mut c, where)}'
	}
	if query.group_by.len > 0 {
		mut parts := []string{cap: query.group_by.len}
		for expr in query.group_by {
			parts << render_expr(dialect, q, num, qm, mut c, expr)
		}
		out += ' GROUP BY ${parts.join(', ')}'
	}
	if having := query.having {
		out += ' HAVING ${render_expr(dialect, q, num, qm, mut c, having)}'
	}
	for set_op in query.set_ops {
		op := match set_op.kind {
			.union { 'UNION' }
			.union_all { 'UNION ALL' }
			.intersect { 'INTERSECT' }
			.except { 'EXCEPT' }
		}
		sub := set_op.query
		inner := render_query_inner(dialect, q, num, qm, mut c, sub)
		if sub.limit >= 0 || sub.offset >= 0 || sub.order_by.len > 0 {
			if dialect == .mysql {
				// MySQL and MariaDB reject duplicate column names in derived tables.
				out += ' ${op} (${inner})'
			} else {
				// SQLite requires a simple SELECT here.
				out += ' ${op} SELECT * FROM (${inner}) AS ${q}v_orm_operand${q}'
			}
		} else {
			out += ' ${op} ${inner}'
		}
	}
	// Ordering and pagination apply to the entire compound query.
	if query.order_by.len > 0 {
		mut parts := []string{cap: query.order_by.len}
		for item in query.order_by {
			parts << '${render_order_expr(dialect, q, item)}${if item.desc { ' DESC' } else { '' }}'
		}
		out += ' ORDER BY ${parts.join(', ')}'
	}
	out += render_limit_offset(dialect, num, qm, mut c, query)
	return out
}

// render_sql_query renders one complete SELECT plan. The returned params are
// in the same order as the `?`/`$n` markers in the returned SQL.
pub fn render_sql_query(dialect SQLDialect, q string, num bool, qm string, start_pos int, query SqlQuery) (string, []Primitive) {
	mut c := RowRenderState{ position: start_pos }
	sql := render_query_inner(dialect, q, num, qm, mut c, &query)
	return sql, c.params
}
