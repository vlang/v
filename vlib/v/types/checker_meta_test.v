module types

import v.flat

fn test_meta_branch_choices_follow_checker_workers_and_scopes() {
	$if vmeta ? {
		mut a := flat.FlatAst{}
		id := a.add_node(flat.Node{ kind: .comptime_if, value: 'value is int' })
		mut tc := TypeChecker.new(a)
		mut integer_worker := tc.fork_for_parallel_check()
		integer_worker.cur_scope = new_scope(integer_worker.file_scope)
		integer_worker.cur_scope.insert_id(flat.source_type_id('value'), 'value', builtin_int_type)
		integer_worker.check_comptime_if(id, *a.node(id))
		assert integer_worker.errors.len == 0, integer_worker.errors.str()
		integer_branch := integer_worker.meta_comptime_branch(id) or { -1 }
		assert integer_branch == 0
		assert tc.meta_comptime_branch(id) == none
		tc.merge_parallel_check_worker_scoped(integer_worker, true)
		merged_integer_branch := tc.meta_comptime_branch(id) or { -1 }
		assert merged_integer_branch == 0

		mut string_worker := tc.fork_for_parallel_check()
		assert string_worker.meta_comptime_branch(id) == none
		string_worker.cur_scope = new_scope(string_worker.file_scope)
		string_worker.cur_scope.insert_id(flat.source_type_id('value'), 'value', builtin_string_type)
		string_worker.check_comptime_if(id, *a.node(id))
		assert string_worker.errors.len == 0, string_worker.errors.str()
		string_branch := string_worker.meta_comptime_branch(id) or { -1 }
		assert string_branch == 1
		unmerged_integer_branch := tc.meta_comptime_branch(id) or { -1 }
		assert unmerged_integer_branch == 0
		tc.merge_parallel_check_worker_scoped(string_worker, true)
		merged_string_branch := tc.meta_comptime_branch(id) or { -1 }
		assert merged_string_branch == 1

		// An invalidated choice must replace the previous selection, rather than
		// letting a later deferred pass execute a branch checked in another scope.
		a.set_node(id, flat.Node{ kind: .comptime_if, value: 'unresolved_meta_condition' })
		string_worker.check_comptime_if(id, *a.node(id))
		assert string_worker.meta_comptime_branch(id) == none
		tc.merge_parallel_check_worker_scoped(string_worker, true)
		assert tc.meta_comptime_branch(id) == none
	}
}
