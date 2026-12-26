module veb

fn test_is_email_like_rejects_spaces() {
	assert !is_email_like('a b@example.com')
	assert !is_email_like(' user@example.com')
	assert is_email_like('user@example.com')
}

struct BindBoolQuery {
	active bool
}

fn test_bind_map_parses_boolean_query_values() {
	mut ctx := Context{
		query: {
			'active': 'true'
		}
		form:  {}
		files: {}
	}
	bound_true := ctx.bind_map[BindBoolQuery]()!
	assert bound_true.active

	ctx.query['active'] = 'false'
	bound_false := ctx.bind_map[BindBoolQuery]()!
	assert !bound_false.active

	ctx.query['active'] = 'yes'
	if _ := ctx.bind_map[BindBoolQuery]() {
		assert false, 'invalid boolean query values must be rejected'
	}
}

fn test_bind_json_key_ignores_empty_and_skip_values() {
	assert bind_json_key('username', ['json:']) == 'username'
	assert bind_json_key('username', ['json: -']) == 'username'
	assert bind_json_key('username', ['json: "name"']) == 'name'
	assert bind_json_key('username', ['required']) == 'username'
}
