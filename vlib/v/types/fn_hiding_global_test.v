module types

import os
import v.parser
import v.pref

fn test_added_global_preserves_prepared_function_lookup() {
	root := os.join_path(os.vtmp_dir(), 'fn_hiding_global_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	first := os.join_path(root, 'alpha.v')
	second := os.join_path(root, 'beta.v')
	os.write_file(first, 'module alpha\nfn hook() {}\n')!
	os.write_file(second, 'module beta\n__global hook int\n')!
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(first)
	mut tc := TypeChecker.new(a)
	assert tc.prepare_collect(a)
	assert !tc.own_fn_hides_global('alpha', 'hook')
	a = p.parse_file(second)
	tc.logical_file_order = [int(a.file_node_ids[0]), int(a.file_node_ids[2])]
	assert tc.collect_continue(a)
	assert tc.own_fn_hides_global('alpha', 'hook')
	assert !tc.own_fn_hides_global('beta', 'hook')
}
