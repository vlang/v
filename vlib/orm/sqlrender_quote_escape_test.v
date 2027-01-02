module orm

// SQL standard identifier quoting escapes an embedded quote by doubling it.
// Without this, an identifier containing the quote character can terminate the
// quoted name early and inject arbitrary SQL.
fn test_render_qname_doubles_embedded_quote_characters() {
	assert render_qname('plain', '"') == '"plain"'
	assert render_qname('a"b', '"') == '"a""b"'
	assert render_qname('a`b', '`') == '`a``b`'
	assert render_qname('alias.field', '"') == '"alias"."field"'
	assert render_qname('alias.f"ld', '"') == '"alias"."f""ld"'
	assert render_qname('a.b.c', '"') == '"a"."b"."c"'
	assert render_qname('a".b"c', '"') == '"a""".' + '"b""c"'
}

fn test_render_sql_query_escapes_quotes_in_identifiers() {
	mut q := new_sql_query('we"ird')
	q.items = [SqlSelectItem{ field: 'col"1' }]
	q.where = sql_predicate('f"ld', .eq, Primitive('value'))

	sql, params := render_sql_query(.sqlite, '"', false, '?', 1, q)
	assert sql == 'SELECT "col""1" FROM "we""ird" WHERE "f""ld" = ?', sql
	assert params.len == 1
	assert params[0] is string
	assert (params[0] as string) == 'value'
}
