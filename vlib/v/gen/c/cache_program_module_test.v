module c

import os
import v.flat
import v.token
import v.types

fn test_cache_program_module_stays_file_scoped_when_module_has_cached_sources() {
	mut a := flat.FlatAst.new()
	cached_file_id := a.add_node(flat.Node{
		kind:  .file
		value: 'runtime_builtin.v'
	})
	cached_module_id := a.add_node(flat.Node{
		kind:  .module_decl
		value: 'builtin'
	})
	program_file_id := a.add_node(flat.Node{
		kind:  .file
		value: 'custom_builtin.v'
	})
	program_module_id := a.add_node(flat.Node{
		kind:  .module_decl
		value: 'builtin'
	})
	mut g := FlatGen.new()
	g.a = &a
	g.top_level_node_ids = [int(cached_file_id), int(cached_module_id), int(program_file_id),
		int(program_module_id)]
	g.set_cache_program_files(&a, ['custom_builtin.v'])
	_, _, program_modules := g.fn_gen_selection_info()
	assert !program_modules['builtin']
}

fn test_synthesized_helpers_follow_the_requesting_file_scope() {
	mut a := flat.FlatAst.new()
	mut g := FlatGen.new()
	g.a = &a
	g.set_cache_program_files(&a, ['main.v'])
	for helper in ['__v3_sum_eq_reflection__Type', '__v3_default_clone_reflection__Type'] {
		node_id := a.add_node(flat.Node{
			kind:  .fn_decl
			value: helper
		})
		node := a.nodes[int(node_id)]
		assert g.is_program_specialization_fn_node_with_qfn(node, int(node_id), helper,
			'main.v')
		assert !g.is_program_specialization_fn_node_with_qfn(node, int(node_id), helper,
			'reflection/type.v')
	}
}

// The program unit defines every auto-str helper: a module object only calls them,
// and the module cache records which ones, for the programs that read the module
// from its header.
fn test_auto_str_helpers_belong_to_the_program() {
	mut a := flat.FlatAst.new()
	mut g := FlatGen.new()
	g.a = &a
	g.set_cache_program_files(&a, ['main.v'])
	helper := '__v3_autostr_reflection__Type'
	node_id := a.add_node(flat.Node{
		kind:  .fn_decl
		value: helper
	})
	node := a.nodes[int(node_id)]
	for file in ['main.v', 'reflection/type.v', 'reflection.vh'] {
		assert g.is_program_specialization_fn_node_with_qfn(node, int(node_id), helper, file)
	}
}

// cache_program_file_matches must accept a program file under any spelling that
// resolves to it, and resolve each written path at most once per memo.
fn test_cache_program_file_matches_resolves_each_written_path_once() {
	root := os.join_path(os.temp_dir(), 'v_cache_program_file_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	program := os.join_path(root, 'main.v')
	other := os.join_path(root, 'other.v')
	os.write_file(program, 'module main\n')!
	os.write_file(other, 'module main\n')!
	program_files := {
		os.real_path(program): true
	}
	// This spelling only matches after resolution (join_path would drop the `.`).
	dotted := root + os.path_separator + '.' + os.path_separator + 'main.v'
	assert !program_files[dotted]
	a := flat.FlatAst.new()
	mut memo := map[string]bool{}
	assert cache_program_file_matches(&a, program_files, dotted, mut memo)
	assert !cache_program_file_matches(&a, program_files, other, mut memo)
	assert memo == {
		dotted: true
		other:  false
	}
	// A memoized answer is used as is; the path is not resolved again.
	mut seeded := {
		other: true
	}
	assert cache_program_file_matches(&a, program_files, other, mut seeded)
	// Without program files nothing matches, and nothing is resolved or memoized.
	mut empty_memo := map[string]bool{}
	assert !cache_program_file_matches(&a, map[string]bool{}, other, mut empty_memo)
	assert empty_memo.len == 0
}

// The table of resolved source paths must not change any answer.
fn test_cache_program_file_matches_answers_the_same_from_the_source_path_table() {
	root := os.join_path(os.temp_dir(), 'v_cache_program_file_table_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	program := os.join_path(root, 'main.v')
	other := os.join_path(root, 'other.v')
	os.write_file(program, 'module main\n')!
	os.write_file(other, 'module main\n')!
	program_files := {
		os.real_path(program): true
	}
	dotted := root + os.path_separator + '.' + os.path_separator + 'main.v'
	mut file_set := token.FileSet.new()
	mut a := flat.FlatAst.new()
	a.source_files[1] = file_set.add_file(dotted, 12)
	a.source_files[2] = file_set.add_file(other, 12)
	a.resolve_source_paths()
	mut memo := map[string]bool{}
	assert cache_program_file_matches(&a, program_files, dotted, mut memo)
	assert !cache_program_file_matches(&a, program_files, other, mut memo)
}

// Every program-file check in cgen resolves through the AST's table of resolved
// source paths instead of resolving the path again.
fn test_program_file_checks_resolve_through_the_source_path_table() {
	mut a := flat.FlatAst.new()
	// An answer only the table can give, so a direct os.real_path would show.
	a.resolved_source_paths['written.v'] = 'recorded.v'
	a.resolve_source_paths()
	mut memo := map[string]bool{}
	assert cache_program_file_matches(&a, {
		'recorded.v': true
	}, 'written.v', mut memo)

	mut g := FlatGen.new()
	g.a = &a
	g.set_cache_program_files(&a, ['written.v'])
	assert g.cache_program_files['recorded.v']

	g.cache_program_files = {
		'recorded.v': true
	}
	for helper in ['__v3_sum_eq_reflection__Type', '__v3_autostr_reflection__Type',
		'__v3_default_clone_reflection__Type'] {
		node_id := a.add_node(flat.Node{
			kind:  .fn_decl
			value: helper
		})
		node := a.nodes[int(node_id)]
		assert g.is_program_specialization_fn_node_with_qfn(node, int(node_id), helper,
			'written.v')
	}
}

// The test files of a test build resolve through the same table.
fn test_test_files_resolve_through_the_source_path_table() {
	mut a := flat.FlatAst.new()
	// An answer only the table can give, so a direct os.real_path would show.
	a.resolved_source_paths['written_test.v'] = 'recorded_test.v'
	a.resolve_source_paths()
	tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	_ = g.gen_with_used_test_options(&a, map[string]bool{}, &tc, true, ['written_test.v'])
	assert g.test_files['written_test.v']
	assert g.test_files['recorded_test.v']
}

fn test_relative_vlib_source_retains_native_helper_prototypes() ! {
	root := os.join_path(os.vtmp_dir(), 'relative_vlib_source_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'os'))!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path('vlib', 'os', 'os_nix.c.v')
	os.write_file(os.join_path(root, source), 'module os\n')!
	previous := os.getwd()
	os.chdir(root)!
	defer { os.chdir(previous) or {} }
	mut g := FlatGen.new()
	g.compiler_vroot = os.real_path(root)
	g.add_c_directive('os', '#include <stdio.h>', false)
	g.note_c_include_directive('os', source)
	assert g.c_source_file_is_in_vlib(source)
	for name in ['v_os_exec_capture_start', 'v_os_execute_capture_start'] {
		assert g.should_emit_c_extern_decl_from_file(name, source, 'os')
	}
	assert !g.should_emit_c_extern_decl_from_file('unrelated_external', source, 'os')
	// A similarly named file under another root is not part of this compiler's vlib.
	g.compiler_vroot = os.join_path(root, 'other')
	assert !g.c_source_file_is_in_vlib(source)
}
