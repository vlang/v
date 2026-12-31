module transform

import v.flat

// Full-SQL lowering. The legacy `sql_select_tail` parser only understands a
// single flat SELECT; this file lowers the richer forms (subqueries, CTEs,
// grouping, set operations) into calls that build an orm.SqlQuery plan.

// sql_full_max_depth bounds recursive lowering (nested subqueries and boolean
// expressions) so pathological source cannot overflow the compiler stack.
const sql_full_max_depth = 64

fn sql_has_full_feature(tokens []string) bool {
	// A full query must start with SELECT or WITH. Callers pass a single
	// statement's tokens; a nested SELECT must be a parenthesized subquery.
	if tokens.len == 0 || tokens[0] !in ['select', 'with'] {
		return false
	}
	if tokens[0] == 'with' {
		return true
	}
	for i, tok in tokens {
		if tok == 'select' && i > 0 {
			return tokens[i - 1] == '('
		}
		if tok == 'group' && i + 1 < tokens.len && tokens[i + 1] == 'by' {
			return true
		}
		if tok == 'having' {
			return true
		}
		if tok in ['union', 'intersect', 'except'] {
			return true
		}
		if tok == 'order' && i + 2 < tokens.len && tokens[i + 2].ends_with('()') {
			return true
		}
	}
	return false
}

fn sql_full_static_call(mut t Transformer, name string, args []flat.NodeId) flat.NodeId {
	return t.make_call('orm.${name}', args)
}

fn sql_full_method(mut t Transformer, base flat.NodeId, name string, args []flat.NodeId) flat.NodeId {
	sel := t.make_selector(base, name, u32(0))
	return t.make_call_expr_typed(sel, args, u32(0))
}

// FullOrderKey is one comma-separated ORDER BY key and its sort direction.
struct FullOrderKey {
	expr string
	desc bool
}

// sql_full_parse_order_keys parses a comma-separated ORDER BY key list starting
// at `start`, returning the keys and the index just past the clause. Each key
// is an identifier (optionally a no-arg call like random()) plus asc/desc.
fn sql_full_parse_order_keys(tokens []string, start int) ?([]FullOrderKey, int) {
	mut keys := []FullOrderKey{}
	mut i := start
	for i < tokens.len {
		mut expr := tokens[i]
		if expr.ends_with('()') {
			// sql_clean_tokens merges a no-arg call into one token; keep the
			// `()` so the renderer emits a valid function call.
			if !sql_token_is_plain_ident(expr[..expr.len - 2]) {
				return none
			}
			i++
		} else {
			if !sql_token_is_plain_ident(expr) {
				return none
			}
			i++
			if i + 1 < tokens.len && tokens[i] == '(' && tokens[i + 1] == ')' {
				expr += '()'
				i += 2
			}
		}
		mut desc := false
		if i < tokens.len && tokens[i] in ['asc', 'desc'] {
			desc = tokens[i] == 'desc'
			i++
		}
		keys << FullOrderKey{ expr: expr, desc: desc }
		if i < tokens.len && tokens[i] == ',' {
			i++
			continue
		}
		break
	}
	return keys, i
}

// sql_full_is_select_keyword reports tokens that are DSL keywords rather than
// column names in the SELECT field list. Emitting them as fields produces
// invalid SQL such as `SELECT `distinct`` or `SELECT `select``.
fn sql_full_is_select_keyword(tok string) bool {
	return tok in ['select', 'dynamic', 'distinct', 'all', 'from', 'where', 'group', 'having',
		'order', 'limit', 'offset']
}

// sql_full_is_qualified_field reports whether tok is a qualified field
// reference such as `table.field` or `alias.field`. Quoted string literals
// (e.g. `'v.lang'`) and floating-point values (e.g. `3.14`) also contain dots
// but must stay on the bind-parameter path, not the field-reference path.
fn sql_full_is_qualified_field(tok string) bool {
	if !tok.contains('.') {
		return false
	}
	if sql_token_is_quoted_string(tok) {
		return false
	}
	if sql_token_is_float_literal(tok) {
		return false
	}
	if !sql_token_is_plain_ident(tok) {
		return false
	}
	parts := tok.split('.')
	if parts.len != 2 {
		return false
	}
	for part in parts {
		if part == '' || !sql_token_is_plain_ident(part) || part.contains('.') {
			return false
		}
		// A part that is itself a float (e.g. `3` in `3.14` was already
		// excluded above, but guard against numeric qualifiers).
		if sql_token_is_int_literal(part) {
			return false
		}
	}
	return true
}

// sql_full_resolved_table_name resolves a FROM name through ORM metadata,
// returning the runtime table name (handling @[table: ...] overrides and the
// default lowercased name). CTE names and unknown identifiers are kept as is.
fn sql_full_resolved_table_name(mut t Transformer, raw string, ctes []FullCTE) string {
	for c in ctes {
		if c.name == raw {
			return raw
		}
	}
	if info := t.sql_table_info(flat.source_type_id(raw)) {
		return t.sql_runtime_table_name(info.name)
	}
	return raw
}

// sql_full_table_info_for returns the transform table info for a FROM name,
// or none for CTEs/aliases without model metadata.
fn sql_full_table_info_for(mut t Transformer, raw string, ctes []FullCTE) ?SqlTransformTableInfo {
	for c in ctes {
		if c.name == raw {
			return none
		}
	}
	return t.sql_table_info(flat.source_type_id(raw))
}

// sql_full_resolved_column resolves a V field name to its SQL column name
// using the FROM table's ORM metadata. Unknown tables/fields are kept as is
// so CTEs and aliases continue to work.
fn sql_full_resolved_column(mut t Transformer, table_raw string, field_raw string, ctes []FullCTE) string {
	if field_raw == '' || field_raw == '*' {
		return field_raw
	}
	// Qualified `qual.field`: resolve the field part via the qualifier's table
	// when it names a real model, otherwise via the current table; keep
	// aliases (e.g. derived-table `d`) as is.
	if field_raw.contains('.') && !sql_token_is_quoted_string(field_raw)
		&& !sql_token_is_float_literal(field_raw) && sql_token_is_plain_ident(field_raw) {
		parts := field_raw.split('.')
		if parts.len == 2 && parts[0] != '' && parts[1] != '' {
			qual := parts[0]
			fname := parts[1]
			if qinfo := t.sql_table_info(flat.source_type_id(qual)) {
				if vfield := t.sql_resolve_table_field_name(qinfo, fname) {
					col := t.sql_transform_field_column_name(qinfo, vfield)
					qtab := t.sql_runtime_table_name(qinfo.name)
					return '${qtab}.${col}'
				}
			}
			// Alias or CTE qualifier: keep the qualifier, resolve the field
			// through the current table when possible.
			if tinfo := sql_full_table_info_for(mut t, table_raw, ctes) {
				if vfield := t.sql_resolve_table_field_name(tinfo, fname) {
					col := t.sql_transform_field_column_name(tinfo, vfield)
					return '${qual}.${col}'
				}
			}
			return field_raw
		}
		return field_raw
	}
	if tinfo := sql_full_table_info_for(mut t, table_raw, ctes) {
		if vfield := t.sql_resolve_table_field_name(tinfo, field_raw) {
			return t.sql_transform_field_column_name(tinfo, vfield)
		}
	}
	return field_raw
}

// sql_full_resolved_qualified resolves a possibly-qualified field reference
// for predicates and ordering, preserving aliases while mapping real tables
// and columns through ORM metadata.
fn sql_full_resolved_qualified(mut t Transformer, table_raw string, raw string, ctes []FullCTE) string {
	return sql_full_resolved_column(mut t, table_raw, raw, ctes)
}

// sql_full_field_value_expr lowers a WHERE/HAVING RHS token through the
// existing SQL value-expression machinery so identifiers, selectors,
// booleans and other supported expressions retain their values and types.
// When the current table is known, field-aware lowering preserves enum and
// relation conversions; otherwise it falls back to generic lowering.
fn sql_full_field_value_expr(mut t Transformer, table_raw string, field_raw string, tok string, ctes []FullCTE) flat.NodeId {
	if tinfo := sql_full_table_info_for(mut t, table_raw, ctes) {
		// Resolve the V field name for type-aware lowering; fall back to
		// generic lowering when the field is unknown (CTE/alias).
		base := if field_raw.contains('.') { field_raw.all_after_last('.') } else { field_raw }
		if vfield := t.sql_resolve_table_field_name(tinfo, base) {
			return t.sql_primitive_from_token_for_field(tinfo, vfield, tok)
		}
	}
	return t.sql_primitive_from_token(tok)
}

struct FullCTE {
	name  string
	query flat.NodeId
}

// sql_full_parse_select parses one SELECT from `tokens` (starting at the token
// after `select`) and returns an expression building an *orm.SqlQuery.
// A nested (`IN (...)`) subquery without a field list selects `id`.
fn sql_full_parse_select(mut t Transformer, tokens []string, nested bool, depth int) ?flat.NodeId {
	default_fields := if nested { ['id'] } else { []string{} }
	return sql_full_parse_select_ctes(mut t, tokens, default_fields, [], depth)
}

// sql_full_parse_select_ctes parses one SELECT; `default_fields` is used when
// the SELECT names no fields (empty means `SELECT *`).
fn sql_full_parse_select_ctes(mut t Transformer, tokens []string, default_fields []string, ctes []FullCTE, depth int) ?flat.NodeId {
	if depth > sql_full_max_depth {
		return none
	}
	mut i := 0
	mut fields := []string{}
	mut is_distinct := false
	for i < tokens.len && tokens[i] != 'from' {
		tok := tokens[i]
		// `select`, `dynamic`, `all` are DSL keywords, not column names; the
		// legacy parser skips them too. `distinct` is a modifier, set on the plan.
		if tok == 'distinct' {
			is_distinct = true
		} else if tok != ',' && !sql_full_is_select_keyword(tok) {
			fields << tok
		}
		i++
	}
	if i >= tokens.len || tokens[i] != 'from' || i + 1 >= tokens.len {
		return none
	}
	if fields.len == 0 {
		fields << default_fields
	}
	table_name := tokens[i + 1]
	i += 2

	resolved_table := sql_full_resolved_table_name(mut t, table_name, ctes)
	mut plan := sql_full_static_call(mut t, 'new_sql_query_heap', [t.make_string_literal(resolved_table)])
	is_count := fields.len == 1 && fields[0] == 'count'
	if is_distinct && !is_count {
		plan = sql_full_method(mut t, plan, 'distinct_rows', [])
	}
	for cte in ctes {
		plan = sql_full_method(mut t, plan, 'with_cte', [
			t.make_string_literal(cte.name),
			cte.query,
		])
	}
	if is_count {
		plan = sql_full_method(mut t, plan, 'count_only', [])
		// The count wraps the whole compound. Its right side inherits SELECT *.
		fields.clear()
	} else {
		for field in fields {
			resolved := sql_full_resolved_column(mut t, table_name, field, ctes)
			plan = sql_full_method(mut t, plan, 'item', [t.make_string_literal(resolved)])
		}
	}

	mut where_tokens := []string{}
	mut order_keys := []FullOrderKey{}
	mut limit_token := ''
	mut offset_token := ''
	mut group_tokens := []string{}
	mut having_tokens := []string{}
	mut set_op := ''
	mut set_tokens := []string{}
	mut union_all := false

	for i < tokens.len {
		tok := tokens[i]
		match tok {
			'join' {
				if i + 3 >= tokens.len || tokens[i + 1] != '(' || tokens[i + 2] != 'select' {
					return none
				}
				close := sql_matching_pair(tokens, i + 1, '(', ')') or { return none }
				sub := sql_full_parse_select(mut t, tokens[i + 3..close], true, depth + 1) or { return none }
				mut alias := ''
				mut j := close + 1
				if j + 1 < tokens.len && tokens[j] == 'as' {
					alias = tokens[j + 1]
					j += 2
				}
				mut on_expr := flat.NodeId(0)
				if j < tokens.len && tokens[j] == 'on' {
					// Stop the ON expression at the next clause boundary so any
					// following WHERE/ORDER/GROUP/LIMIT keeps being parsed.
					on_end := sql_full_clause_end(tokens, j + 1)
					if on_end <= j + 1 {
						return none
					}
					on_expr = sql_full_parse_expr(mut t, tokens[j + 1..on_end], table_name, ctes, depth + 1) or { return none }
					j = on_end
				}
				if on_expr == 0 {
					return none
				}
				from_args := [sub, t.make_string_literal(alias)]
				from_call := sql_full_static_call(mut t, 'sql_from_query', from_args)
				kind_id := t.make_ident('orm.SqlJoinKind.inner')
				args := [kind_id, from_call, on_expr]
				plan = sql_full_method(mut t, plan, 'join_from', args)
				// Resume at the clause after the ON expression instead of ending
				// the loop, which would drop later WHERE/ORDER/GROUP clauses.
				i = j
				continue
			}
			'where' {
				start := i + 1
				i = sql_full_clause_end(tokens, start)
				where_tokens = tokens[start..i]
				continue
			}
			'group' {
				if i + 1 < tokens.len && tokens[i + 1] == 'by' {
					start := i + 2
					i = sql_full_clause_end(tokens, start)
					group_tokens = tokens[start..i]
					continue
				}
			}
			'having' {
				start := i + 1
				i = sql_full_clause_end(tokens, start)
				having_tokens = tokens[start..i]
				continue
			}
			'order' {
				if i + 2 >= tokens.len || tokens[i + 1] != 'by' {
					return none
				}
				order_keys, i = sql_full_parse_order_keys(tokens, i + 2) or { return none }
				continue
			}
			'limit', 'offset' {
				if i + 1 >= tokens.len {
					return none
				}
				// Keep the raw token: an int literal becomes a constant, while a
				// variable (e.g. `limit n`) becomes a runtime value expression,
				// mirroring the legacy sql_int_expr_from_token path.
				if tok == 'limit' {
					limit_token = tokens[i + 1]
				} else {
					offset_token = tokens[i + 1]
				}
				i += 2
				continue
			}
			'union', 'intersect', 'except' {
				set_op = tok
				set_tokens = tokens[i + 1..]
				if set_op == 'union' && set_tokens.len > 0 && set_tokens[0] == 'all' {
					union_all = true
					set_tokens = set_tokens[1..]
				}
				break
			}
			else {}
		}
		i++
	}

	if where_tokens.len > 0 {
		expr := sql_full_parse_expr(mut t, where_tokens, table_name, ctes, depth + 1) or { return none }
		plan = sql_full_method(mut t, plan, 'where_expr', [expr])
	}
	for g in group_tokens {
		// Group fields are comma-separated; tokens come from a raw space split,
		// so a comma may be attached (`title,`) or its own token. Emit one raw
		// expression per field, never a bare comma (which doubled the separator).
		for part in g.split(',') {
			field := part.trim_space()
			if field == '' {
				continue
			}
			resolved := sql_full_resolved_column(mut t, table_name, field, ctes)
			raw := sql_full_static_call(mut t, 'sql_raw', [t.make_string_literal(resolved)])
			plan = sql_full_method(mut t, plan, 'group', [raw])
		}
	}
	if having_tokens.len > 0 {
		expr := sql_full_parse_expr(mut t, having_tokens, table_name, ctes, depth + 1) or { return none }
		plan = sql_full_method(mut t, plan, 'having_expr', [expr])
	}
	for key in order_keys {
		// Resolve plain identifiers through ORM metadata; keep function calls
		// such as `random()` as is.
		resolved_expr := if key.expr.ends_with('()') {
			key.expr
		} else {
			sql_full_resolved_column(mut t, table_name, key.expr, ctes)
		}
		plan = sql_full_method(mut t, plan, 'order', [
			t.make_string_literal(resolved_expr),
			t.make_bool_literal(key.desc),
		])
	}
	if limit_token != '' {
		plan = sql_full_method(mut t, plan, 'take', [t.sql_int_expr_from_token(limit_token)])
	}
	if offset_token != '' {
		plan = sql_full_method(mut t, plan, 'skip', [t.sql_int_expr_from_token(offset_token)])
	}
	if set_op != '' && set_tokens.len > 2 && set_tokens[0] == 'select' {
		// The right side of a set operation defaults to the left side's
		// field list, so both sides produce the same columns.
		right := sql_full_parse_select_ctes(mut t, set_tokens[1..], fields, [], depth + 1) or {
			return none
		}
		method := match set_op {
			'union' { 'union' }
			'intersect' { 'intersect' }
			else { 'except' }
		}
		args := if set_op == 'union' { [right, t.make_bool_literal(union_all)] } else { [right] }
		plan = sql_full_method(mut t, plan, method, args)
	}
	return plan
}

fn sql_full_clause_end(tokens []string, start int) int {
	mut depth := 0
	mut i := start
	for i < tokens.len {
		tok := tokens[i]
		if tok == '(' {
			depth++
		} else if tok == ')' {
			if depth == 0 {
				break
			}
			depth--
		} else if depth == 0 && tok in [
			'where',
			'group',
			'having',
			'order',
			'limit',
			'offset',
			'join',
			'union',
			'intersect',
			'except',
		] {
			break
		}
		i++
	}
	return i
}

// sql_full_parse_expr parses a boolean expression of predicates, mirroring the
// legacy sql_where_condition. It recurses on AND/OR at paren depth zero so a
// compound WHERE/HAVING/ON is not silently truncated to its first predicate.
fn sql_full_parse_expr(mut t Transformer, tokens []string, table_raw string, ctes []FullCTE, depth int) ?flat.NodeId {
	return sql_full_parse_or(mut t, tokens, table_raw, ctes, depth)
}

struct SqlBoolSplit {
	left  []string
	op    string
	right []string
}

// sql_full_split_bool finds the first top-level operator from ops, ignoring
// operators nested inside parentheses (including subquery arguments).
fn sql_full_split_bool(tokens []string, ops []string) ?SqlBoolSplit {
	mut depth := 0
	for i, tok in tokens {
		if tok == '(' {
			depth++
		} else if tok == ')' {
			if depth > 0 {
				depth--
			}
		} else if depth == 0 && tok in ops {
			if i > 0 && i + 1 < tokens.len {
				return SqlBoolSplit{
					left:  tokens[..i]
					op:    tok
					right: tokens[i + 1..]
				}
			}
		}
	}
	return none
}

fn sql_full_parse_or(mut t Transformer, tokens []string, table_raw string, ctes []FullCTE, depth int) ?flat.NodeId {
	if depth > sql_full_max_depth {
		return none
	}
	if s := sql_full_split_bool(tokens, ['||', 'or']) {
		left := sql_full_parse_and(mut t, s.left, table_raw, ctes, depth + 1) or { return none }
		right := sql_full_parse_or(mut t, s.right, table_raw, ctes, depth + 1) or { return none }
		return sql_full_static_call(mut t, 'sql_or', [left, right])
	}
	return sql_full_parse_and(mut t, tokens, table_raw, ctes, depth + 1)
}

fn sql_full_parse_and(mut t Transformer, tokens []string, table_raw string, ctes []FullCTE, depth int) ?flat.NodeId {
	if depth > sql_full_max_depth {
		return none
	}
	if s := sql_full_split_bool(tokens, ['&&', 'and']) {
		left := sql_full_parse_not(mut t, s.left, table_raw, ctes, depth + 1) or { return none }
		right := sql_full_parse_and(mut t, s.right, table_raw, ctes, depth + 1) or { return none }
		return sql_full_static_call(mut t, 'sql_and', [left, right])
	}
	return sql_full_parse_not(mut t, tokens, table_raw, ctes, depth + 1)
}

fn sql_full_parse_not(mut t Transformer, tokens []string, table_raw string, ctes []FullCTE, depth int) ?flat.NodeId {
	if depth > sql_full_max_depth {
		return none
	}
	if tokens.len > 0 && (tokens[0] == 'not' || tokens[0] == '!') {
		inner := sql_full_parse_not(mut t, tokens[1..], table_raw, ctes, depth + 1) or { return none }
		return sql_full_static_call(mut t, 'sql_not', [inner])
	}
	return sql_full_parse_primary(mut t, tokens, table_raw, ctes, depth + 1)
}

fn sql_full_parse_primary(mut t Transformer, tokens []string, table_raw string, ctes []FullCTE, depth int) ?flat.NodeId {
	if depth > sql_full_max_depth {
		return none
	}
	if tokens.len == 0 {
		return none
	}
	// Fully parenthesized sub-expression: strip the outer pair and recurse.
	if tokens[0] == '(' && tokens[tokens.len - 1] == ')' {
		close := sql_matching_pair(tokens, 0, '(', ')') or { return none }
		if close == tokens.len - 1 && close > 1 {
			return sql_full_parse_or(mut t, tokens[1..close], table_raw, ctes, depth + 1)
		}
	}
	if tokens.len < 3 {
		return none
	}
	if tokens[0] == 'exists' && tokens[1] == '(' && tokens[2] == 'select'
		&& tokens[tokens.len - 1] == ')' {
		inner := sql_full_parse_select(mut t, tokens[3..tokens.len - 1], true, depth + 1) or { return none }
		return sql_full_static_call(mut t, 'sql_exists', [inner])
	}
	field := tokens[0]
	op := tokens[1]
	resolved_field := sql_full_resolved_qualified(mut t, table_raw, field, ctes)
	if op == 'in' || op == 'not_in' || op == '!in' {
		if tokens.len >= 5 && tokens[2] == '(' && tokens[3] == 'select' {
			inner_tokens := tokens[4..tokens.len - 1]
			inner := sql_full_parse_select(mut t, inner_tokens, true, depth + 1) or { return none }
			name := if op == 'in' { 'sql_in_query' } else { 'sql_not_in_query' }
			return sql_full_static_call(mut t, name, [
				t.make_string_literal(resolved_field),
				inner,
			])
		}
	}
	if op in ['=', '=='] && tokens.len >= 5 && tokens[2] == '(' && tokens[3] == 'select' {
		inner := sql_full_parse_select(mut t, tokens[4..tokens.len - 1], true, depth + 1) or { return none }
		return sql_full_static_call(mut t, 'sql_eq_query', [
			t.make_string_literal(resolved_field),
			inner,
		])
	}
	if sql_full_is_qualified_field(tokens[2]) && op in ['==', '='] {
		return sql_full_static_call(mut t, 'sql_field_eq', [
			t.make_string_literal(resolved_field),
			t.make_string_literal(sql_full_resolved_qualified(mut t, table_raw, tokens[2], ctes)),
		])
	}
	kind := match op {
		'==', '=' { 'eq' }
		'!=', '<>' { 'neq' }
		'>' { 'gt' }
		'<' { 'lt' }
		'>=' { 'ge' }
		'<=' { 'le' }
		else { return none }
	}
	return sql_full_static_call(mut t, 'sql_predicate', [
		t.make_string_literal(resolved_field),
		t.make_ident('orm.OperationKind.${kind}'),
		sql_full_field_value_expr(mut t, table_raw, field, tokens[2], ctes),
	])
}

// sql_full_ctes parses leading `with name as (select ...)` clauses and returns
// the CTE expressions plus the index of the main select token.
fn sql_full_ctes(mut t Transformer, tokens []string, depth int) ?([]FullCTE, int) {
	mut ctes := []FullCTE{}
	mut i := 0
	if tokens.len == 0 || tokens[0] != 'with' {
		return ctes, 0
	}
	i = 1
	for i < tokens.len && tokens[i] != 'select' {
		name := tokens[i]
		if i + 2 >= tokens.len || tokens[i + 1] != 'as' || tokens[i + 2] != '(' {
			return none
		}
		if !sql_token_is_plain_ident(name) {
			return none
		}
		close := sql_matching_pair(tokens, i + 2, '(', ')') or { return none }
		// Skip the nested `select` keyword; the parser expects tokens after it.
		start := if i + 3 < close && tokens[i + 3] == 'select' { i + 4 } else { i + 3 }
		inner := tokens[start..close]
		query := sql_full_parse_select(mut t, inner, true, depth + 1) or { return none }
		ctes << FullCTE{ name: name, query: query }
		i = close + 1
		if i < tokens.len && tokens[i] == ',' {
			i++
		}
	}
	if i >= tokens.len || tokens[i] != 'select' {
		return none
	}
	return ctes, i
}

// try_full_sql_tokens lowers a full-SQL block directly from raw tokens. It runs
// before the legacy statement parser, which rejects clauses it does not know.
fn (mut t Transformer) try_full_sql_tokens(tokens []string, db_expr flat.NodeId) ?flat.NodeId {
	if !sql_has_full_feature(tokens) {
		return none
	}
	// `dynamic select` carries a runtime where_expr (QueryData) that has no
	// representation in the SqlQuery plan. Lowering it would drop the filter,
	// so leave dynamic statements to the legacy transform path.
	if tokens.len > 0 && tokens[0] == 'dynamic' {
		return none
	}
	_, select_idx := sql_full_ctes(mut t, tokens, 0) or { return none }
	if select_idx >= tokens.len {
		return none
	}
	// A multi-statement block goes through the statement parser, which hands
	// each SELECT its own tokens; lowering the whole block as one query would
	// render the following statements as part of its last clause.
	if sql_stmt_end(tokens, select_idx + 1) < tokens.len {
		return none
	}
	stmt := t.sql_full_select_stmt(tokens, select_idx) or { return none }
	return t.try_full_sql_select(tokens, stmt, db_expr)
}

// sql_full_select_stmt builds the result metadata (model and selected fields)
// for a full-SQL SELECT whose `select` keyword is at `select_idx`.
fn (t &Transformer) sql_full_select_stmt(tokens []string, select_idx int) ?SqlTransformStmt {
	if select_idx >= tokens.len || tokens[select_idx] != 'select' {
		return none
	}
	// Find the FROM table after the SELECT keyword.
	mut from_idx := -1
	for i := select_idx + 1; i < tokens.len; i++ {
		if tokens[i] == 'from' && i + 1 < tokens.len {
			from_idx = i
			break
		}
	}
	if from_idx < 0 {
		return none
	}
	table_name := tokens[from_idx + 1]
	if !sql_token_is_plain_ident(table_name) {
		return none
	}
	// The FROM table may be a CTE name; the QueryBuilder still needs a real
	// model struct for result metadata, so pick the first token that names one.
	mut model := SqlTransformTableInfo{ name: flat.source_type_id(table_name) }
	for tok in tokens {
		if !sql_token_is_plain_ident(tok) {
			continue
		}
		if info := t.sql_table_info(flat.source_type_id(tok)) {
			model = info
			break
		}
	}
	mut fields := []string{}
	for i := select_idx + 1; i < from_idx; i++ {
		if sql_token_is_plain_ident(tokens[i]) && !sql_full_is_select_keyword(tokens[i]) {
			fields << tokens[i]
		}
	}
	kind := if fields.len == 1 && fields[0] == 'count' {
		SqlTransformStmtKind.count
	} else {
		SqlTransformStmtKind.select
	}
	return SqlTransformStmt{
		kind:   kind
		table:  model
		fields: fields
	}
}

// try_full_sql_select lowers a SELECT statement that needs full-SQL features.
// It returns none when the statement is a plain legacy SELECT.
fn (mut t Transformer) try_full_sql_select(tokens []string, stmt SqlTransformStmt, db_expr flat.NodeId) ?flat.NodeId {
	if !sql_has_full_feature(tokens) {
		return none
	}
	// Dynamic statements carry a runtime where_expr that the plan cannot hold;
	// leave them to the legacy transform (see try_full_sql_tokens).
	if stmt.is_dynamic || (tokens.len > 0 && tokens[0] == 'dynamic') {
		return none
	}
	ctes, select_idx := sql_full_ctes(mut t, tokens, 0) or { return none }
	if select_idx >= tokens.len {
		return none
	}
	plan := sql_full_parse_select_ctes(mut t, tokens[select_idx + 1..], [], ctes, 0) or { return none }
	mut qb := t.sql_new_query_call(stmt.table.name, db_expr)
	if stmt.kind != .count {
		// Preserve the result type metadata used by map_row.
		qb = t.sql_query_builder_method_call(qb, 'v_sql_select_fields', [
			t.sql_string_array(stmt.fields),
		], flat.source_type_id('QueryBuilder'))
	}
	with_plan := sql_full_method(mut t, qb, 'v_sql_plan', [plan])
	method := if stmt.kind == .count { 'count' } else { 'query' }
	result := sql_full_method(mut t, with_plan, method, [])
	return result
}
