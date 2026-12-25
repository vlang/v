module db

fn test_pg_placeholder_count_counts_highest_index() {
	assert pg_placeholder_count('select 1') == 0
	assert pg_placeholder_count('select $1') == 1
	assert pg_placeholder_count('select $1, $2') == 2
	// A repeated placeholder is one parameter...
	assert pg_placeholder_count('select $1 + $1') == 1
	// ...but a gap still needs every lower index bound: $2 alone means two.
	assert pg_placeholder_count('select $2') == 2
	assert pg_placeholder_count('select $10') == 10
}

fn test_pg_placeholder_count_skips_strings_and_identifiers() {
	assert pg_placeholder_count("select '$1', $2") == 2
	assert pg_placeholder_count('select "$3", $1') == 1
	// E'' strings honour backslash escapes, so the quote after \' does not end it.
	assert pg_placeholder_count("select E'\\' $9', $3") == 3
}

fn test_pg_placeholder_count_skips_dollar_quotes() {
	assert pg_placeholder_count('select $$ $3 $$, $1') == 1
	assert pg_placeholder_count('select $body$ $9 $body$, $2') == 2
	// A different tag inside the body does not close it.
	assert pg_placeholder_count('select $outer$ $$ $9 $outer$, $1') == 1
	// An unterminated dollar quote swallows the rest, as the server would.
	assert pg_placeholder_count('select $1, $tag$ $9') == 1
}

fn test_pg_placeholder_count_skips_comments() {
	assert pg_placeholder_count('select $1 -- $9\n') == 1
	assert pg_placeholder_count('select $1 /* $9 */') == 1
	// Block comments nest.
	assert pg_placeholder_count('select $1 /* a /* $9 */ b */, $2') == 2
}

fn test_pg_placeholder_count_lone_dollar_is_not_a_quote() {
	assert pg_placeholder_count('select $1, price $ 2') == 1
	assert pg_placeholder_count('select $abc, $1') == 1
}
