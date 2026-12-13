fn report_with_optional_map(id string, args ?map[string]string) !string {
	if m := args {
		return '${id}:${m.len}'
	}
	return id
}

fn test_skipped_optional_arg_before_or() {
	// The `none` inserted for the skipped argument must keep the parameter's
	// type, not the `or` expression's result type.
	assert (report_with_optional_map('ok') or { 'err' }) == 'ok'
	assert (report_with_optional_map('x', {
		'a': 'b'
	}) or { 'err' }) == 'x:1'
}
