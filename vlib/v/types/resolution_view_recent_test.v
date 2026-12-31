module types

import v.flat

fn test_resolution_type_views_preserve_file_context_across_recent_hits_and_file_switches() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'caller.v'
	tc.cur_module = 'caller'
	tc.structs[flat.source_type_id('left.Item')] = []StructField{}
	tc.structs[flat.source_type_id('right.Item')] = []StructField{}
	tc.file_modules['left.v'] = 'left'
	tc.file_modules['right.v'] = 'right'
	for file in ['left.v', 'left.v'.clone(), 'right.v', 'right.v'.clone(), 'left.v'] {
		module_name := tc.file_modules[file] or { panic('missing file module') }
		for source in ['[]Item', '?Item', '&Item'] {
			fresh := tc.fork_type_parse_view(file, module_name)
			expected := fresh.parse_resolution_type(flat.source_type_id(source))
			assert tc.parse_resolution_type_in_file(flat.source_type_id(source), file) == expected
		}
	}
	assert tc.cur_file == 'caller.v'
	assert tc.cur_module == 'caller'
}

fn test_reset_resolution_type_views_discards_recent_file_context() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('left.Item')] = []StructField{}
	tc.structs[flat.source_type_id('right.Item')] = []StructField{}
	tc.file_modules['source.v'] = 'left'
	source := flat.source_type_id('[]Item')
	assert tc.parse_resolution_type_in_file(source, 'source.v').name() == '[]left.Item'
	tc.file_modules['source.v'] = 'right'
	tc.reset_resolution_type_view_cache()
	assert tc.parse_resolution_type_in_file(source, 'source.v').name() == '[]right.Item'
	tc.disable_resolution_type_view_cache()
	tc.file_modules['source.v'] = 'left'
	assert tc.parse_resolution_type_in_file(source, 'source.v').name() == '[]left.Item'
	assert isnil(tc.resolution_type_views)
}

fn test_const_eval_view_is_reused_until_the_constants_change() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.cur_file = 'caller.v'
	tc.cur_module = 'caller'
	left := tc.const_eval_view_in_file('left.v', 'left')
	right := tc.const_eval_view_in_file('right.v', 'right')
	assert left.cur_file == 'left.v' && left.cur_module == 'left'
	assert right.cur_file == 'right.v' && right.cur_module == 'right'
	assert voidptr(tc.const_eval_view_in_file('left.v', 'left')) == voidptr(left)
	// A constant initializer evaluates the constants of other files through its own view.
	assert voidptr(left.const_eval_view_in_file('right.v', 'right')) == voidptr(right)
	tc.const_types['left.size'] = builtin_int_type
	tc.const_exprs['left.size'] = flat.NodeId(0)
	updated := tc.const_eval_view_in_file('left.v', 'left')
	assert voidptr(updated) != voidptr(left)
	assert 'left.size' in updated.const_exprs
	tc.disable_resolution_type_view_cache()
	assert tc.const_eval_view_in_file('left.v', 'left').cur_module == 'left'
	assert isnil(tc.resolution_type_views)
}
