// vtest vflags: -w

fn match() int {
	return 7
}

fn parenthesized_match_expr(value int) int {
	return match value {
		1 { 11 }
		else { 22 }
	}
}

fn test_parenthesized_match_header() {
	mut result := 0
	match (2) {
		1 { result = 11 }
		2 { result = 22 }
		else { result = 33 }
	}
	assert result == 22
	assert parenthesized_match_expr(1) == 11
	assert parenthesized_match_expr(2) == 22
}

fn parenthesized_match_infix_expr(a int, b int) string {
	return match (a << 4) | b {
		18 { 'ok' }
		else { 'else' }
	}
}

fn test_parenthesized_match_infix_subject() {
	a := 1
	b := 2
	mut result := ''
	match (a << 4) | b {
		18 { result = 'ok' }
		else { result = 'else' }
	}
	assert result == 'ok'
	assert parenthesized_match_infix_expr(a, b) == 'ok'
	assert parenthesized_match_infix_expr(a, 3) == 'else'
}

fn test_keyword_named_function_call_remains_unambiguous() {
	assert match() == 7
	assert match() + 2 * 3 == 13
	assert match() | 8 == 15
}
