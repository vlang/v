module c

import os
import v.cmdexec
import v.flat
import v.markused
import v.modulecache
import v.parser
import v.pref
import v.token
import v.transform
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

fn test_top_level_asm_keeps_file_ownership_and_conditional_guards() ! {
	root := os.join_path(os.vtmp_dir(), 'top_level_asm_owners_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	entry := root + os.path_separator + '.' + os.path_separator + 'entry.v'
	test_file := os.join_path(root, 'package_test.v')
	dependency := os.join_path(root, 'dependency.v')
	inline_only := os.join_path(root, 'inline_only.v')
	for file, module_name in {
		entry:      'entry_package'
		test_file:  'tested_package'
		dependency: 'dependency'
	} {
		os.write_file(file, 'module ${module_name}
\$if linux {
	asm amd64 {
		.global ${module_name}_asm_label
		${module_name}_asm_label:
		.byte 7
	}
}
')!
	}
	os.write_file(inline_only, 'module inline_only
fn nop() {
	asm amd64 {
		nop
	}
}
')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('linux', 'amd64')!
	prefs.output_cross_c = true
	// Build a retained conditional AST to exercise the generator's guarded output.
	prefs.preserve_comptime_conditionals = true
	mut p := parser.Parser.new(prefs)
	defer { p.a.free_parents() }
	for file in [dependency, entry, test_file, inline_only] {
		p.parse_file(file)
	}
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.a.nodes.any(it.kind == .comptime_if)
	p.a.resolve_source_paths()
	mut tc := types.TypeChecker.new(p.a)
	tc.collect(p.a)
	for body_only in [false, true] {
		mut g := FlatGen.new()
		g.a = p.a
		g.tc = &tc
		g.set_target(prefs.target)
		g.set_cache_split(true)
		g.set_output_cross_c(true)
		g.set_program_body_only(body_only)
		g.set_cache_program_files(p.a, [os.real_path(entry)])
		g.test_files[test_file] = true
		g.writeln('/* V3CACHE_BODY_BEGIN */')
		g.gen_top_level_asm()
		g.writeln('/* V3CACHE_BODY_END */')
		source := g.sb.str()
		split := modulecache.split_generated_c(source)!
		main := split.modules['main']
		assert main.contains('entry_package_asm_label'), source
		assert main.contains('tested_package_asm_label'), source
		assert !main.contains('dependency_asm_label'), source
		assert main.count('#if') == 2, source
		assert main.count('#endif') == 2, source
		assert 'inline_only' !in split.modules, source
		if body_only {
			assert split.modules.len == 1, source
		} else {
			assert split.modules.len == 2, source
			imported := split.modules['dependency']
			assert imported.contains('dependency_asm_label'), source
			assert imported.count('#if') == 1, source
			assert imported.count('#endif') == 1, source
			assert !imported.contains('entry_package_asm_label'), source
			assert !imported.contains('tested_package_asm_label'), source
		}
	}
}

fn test_top_level_asm_links_in_monolithic_parallel_cold_and_warm_builds() ! {
	$if !amd64 || (!linux && !freebsd) {
		return
	}
	cc := os.find_abs_path_of_executable('gcc') or {
		os.find_abs_path_of_executable('clang') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'top_level_asm_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'asmdata'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'top_level_asm_cache' }\n")!
	os.write_file(os.join_path(root, 'asmdata', 'data.v'), 'module asmdata
asm amd64 {
	.global v3_cache_imported_asm_value
	v3_cache_imported_asm_value:
	.quad 35
}
pub fn value() i64 {
	mut result := i64(0)
	asm amd64 {
		mov result, [rip + v3_cache_imported_asm_value]
		; =r (result)
	}
	return result
}
')!
	source := os.join_path(root, 'main.v')
	executable := os.join_path(root, 'probe')
	for mode in ['uncached', 'parallel', 'cold', 'warm'] {
		// Editing the entry assembly must not replace the imported module's object.
		value := if mode == 'warm' { 41 } else { 37 }
		os.write_file(source, 'import asmdata
asm amd64 {
	.global v3_cache_main_asm_value
	v3_cache_main_asm_value:
	.quad ${value}
}
fn main() {
	mut result := i64(0)
	asm amd64 {
		mov result, [rip + v3_cache_main_asm_value]
		; =r (result)
	}
	assert result == ${value}
	assert asmdata.value() == 35
	println(result + asmdata.value())
}
')!
		mut args := ['-no-retry-compilation', '-cc', cc, '-gc', 'none', '-show-timings', '-o',
			executable]
		if mode in ['uncached', 'parallel'] {
			args << '-nocache'
		}
		if mode == 'parallel' {
			args << ['-parallel-cc', '-showcc']
		}
		args << source
		compiled := cmdexec.run_in_merged_with_env(@VEXE, args, root, {
			'VFLAGS':                              ''
			'V3CACHE':                             os.join_path(root, 'cache')
			'V3_CACHE_TRACE':                      '1'
			'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
			'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
			'VJOBS':                               '2'
		})
		assert compiled.exit_code == 0, '${mode}: ${compiled.output}'
		if mode == 'parallel' {
			assert compiled.output.contains('unit_0.c'), compiled.output
			assert compiled.output.contains('unit_1.c'), compiled.output
		}
		if mode == 'warm' {
			header_count := compiled.output.all_after('parsed .vh files').trim_space().all_before(' ').int()
			assert header_count > 0, compiled.output
		}
		run := os.exec([executable])
		assert run.exit_code == 0, '${mode}: ${run.output}'
		assert run.output.trim_space() == '${value + 35}', '${mode}: ${run.output}'
	}
}

fn test_cached_c_structs_keep_their_individual_source_ownership() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_c_struct_source_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	native_source := os.join_path(root, 'native.c.v')
	owned_source := os.join_path(root, 'owned.v')
	main_source := os.join_path(root, 'main.v')
	native_header := os.join_path(root, 'native.h')
	header_path := os.join_path(root, 'bindings.vh')
	os.write_file(native_source, 'module bindings\npub struct C.cache_native { value i32 }\n')!
	os.write_file(owned_source, 'module bindings\npub struct C.cache_owned { value i32 }\npub struct Holder { native C.cache_native owned C.cache_owned }\n')!
	os.write_file(native_header, 'typedef struct cache_native { int value; } cache_native;\n')!
	// The include belongs to a different module, as sokol.c supplies the headers
	// for sokol.gfx. Sharing a cached module must not change either struct's owner.
	os.write_file(main_source, 'module main\n#include "${native_header}"\nfn main() {}\n')!
	cc := os.find_abs_path_of_executable('cc') or { '' }
	mut header := ''
	mut probes := []string{cap: 2}
	for warm in [false, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_files(if warm {
			[header_path, main_source]
		} else {
			[native_source, owned_source, main_source]
		})
		assert p.diagnostics.len == 0, p.diagnostics.str()
		if warm {
			a.cached_header_sources[header_path] = owned_source
			a.cached_header_module_sources[header_path] = [native_source, owned_source]
		}
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		mut g := FlatGen.new()
		g.compiler_vroot = root
		output := g.gen_with_used_options(a, map[string]bool{}, &tc, true)
		assert !output.contains('struct cache_native {'), 'warm=${warm}\n${output}'
		owned := 'struct cache_owned {'
		assert output.contains(owned), 'warm=${warm}\n${output}'
		// Compile the actual generated V-owned body beside the opaque native
		// header. Native code remains responsible for cache_native's definition.
		declaration := owned + output.all_after(owned).all_before('};') + '};\n'
		probe := os.join_path(root, 'ownership_${warm}.c')
		os.write_file(probe, '#include <stdint.h>\ntypedef int32_t i32;\n#include "${native_header}"\n' + declaration +
			'void check(void) { cache_native native = {1}; struct cache_owned owned = {2}; (void)native; (void)owned; }\n')!
		probes << probe
		regenerated := modulecache.module_header_with_const_order(a, &tc, 'bindings', root,
			map[string]string{}, []string{})
		if warm {
			assert regenerated == header
		} else {
			header = regenerated
			os.write_file(header_path, header)!
		}
	}
	if cc.len > 0 {
		compiled := cmdexec.run(cc, ['-std=c11', '-Werror', '-fsyntax-only', ...probes])
		assert compiled.exit_code == 0, compiled.output
	}
}

fn test_incremental_cgen_declares_new_tuple_payloads_before_wrappers() {
	source_path := os.join_path(os.vtmp_dir(), 'incremental_tuple_declarations_${os.getpid()}.v')
	os.write_file(source_path, 'module main

fn pair() ?(i64, string) {
	return 1, "one"
}

fn result_pair() !(u64, bool) {
	return u64(2), true
}

fn main() {
	a, b := pair() or { return }
	c, d := result_pair() or { return }
	println(a)
	println(b)
	println(c)
	println(d)
}
') or { panic(err) }
	defer {
		os.rm(source_path) or {}
	}
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(source_path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.diagnose_unknown_calls = true
	tc.diagnostic_files[source_path] = true
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	for cached in [false, true] {
		mut g := FlatGen.new()
		g.set_cache_split(true)
		g.set_program_body_only(true)
		g.set_incremental_fn_names({
			'pair':        true
			'result_pair': true
			'main':        true
		})
		if cached {
			g.set_cached_support_declarations('typedef struct multi_return_i64_string multi_return_i64_string;
struct multi_return_i64_string { i64 arg0; string arg1; };
typedef struct multi_return_u64_bool multi_return_u64_bool;
struct multi_return_u64_bool { u64 arg0; bool arg1; };')
		}
		output := g.gen_with_used_options(a, used_fns, &tc, true)
		for tuple, wrapper in {
			'multi_return_i64_string': '__v_option'
			'multi_return_u64_bool':   '__v_result'
		} {
			forward := 'typedef struct ${tuple} ${tuple};'
			definition := 'struct ${tuple} {'
			if cached {
				assert !output.contains(forward), output
				assert !output.contains(definition), output
			} else {
				forward_position := output.index(forward) or { -1 }
				tuple_position := output.index(definition) or { -1 }
				wrapper_position := output.index('typedef struct ${wrapper}_${tuple}') or { -1 }
				assert forward_position >= 0, output
				assert tuple_position > forward_position, output
				assert wrapper_position > tuple_position, output
			}
		}
	}
}

fn test_final_cached_signatures_declare_tuple_payloads_before_wrappers() {
	for is_result in [false, true] {
		mut a := flat.FlatAst.new()
		fn_id := a.add_node(flat.Node{ kind: .fn_decl, value: 'pair' })
		mut tc := types.TypeChecker.new(&a)
		tc.structs[flat.source_type_id('dep.Box')] = [types.StructField{
			name: 'child'
			typ:  types.Struct{ name_id: flat.source_type_id('dep.Child') }
		}]
		tc.structs[flat.source_type_id('dep.Child')] = [types.StructField{
			name: 'value'
			typ:  types.int_
		}]
		tc.structs[flat.source_type_id('dep.Unused')] = []types.StructField{}
		payload := types.Type(types.MultiReturn{
			types: [
				types.Type(types.Struct{ name_id: flat.source_type_id('dep.Box') }),
				types.Type(types.string_),
			]
		})
		tc.fn_ret_types['dep.pair'] = if is_result {
			types.Type(types.ResultType{ base_type: payload })
		} else {
			types.Type(types.OptionType{ base_type: payload })
		}
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.cache_decl_demand = true
		g.decl_types_ready = true
		g.optional_types_ready = true
		g.multi_return_types_ready = true
		g.fn_gen_items = [
			FlatFnGenItem{ node_id: fn_id, module: 'dep', file: 'dep.v', c_name: 'dep__pair' },
		]
		g.gen_type_declaration_block()
		output := g.sb.str()
		child_position := output.index('struct dep__Child {') or { -1 }
		box_position := output.index('struct dep__Box {') or { -1 }
		tuple_position := output.index('struct multi_return_dep__Box_string {') or { -1 }
		wrapper := if is_result { '__v_result' } else { '__v_option' }
		wrapper_position := output.index('typedef struct ${wrapper}_multi_return_dep__Box_string') or {
			-1
		}
		assert child_position >= 0, output
		assert box_position > child_position, output
		assert tuple_position > box_position, output
		assert wrapper_position > tuple_position, output
		assert !output.contains('dep__Unused'), output
	}
}

fn test_cached_header_retains_its_vlib_source_classification() {
	mut a := flat.FlatAst.new()
	a.cached_header_sources['/cache/builtin.vh'] = '/repo/vlib/builtin/array.v'
	a.cached_header_sources['/cache/user.vh'] = '/repo/project/user.v'
	mut g := FlatGen.new()
	g.a = &a
	g.compiler_vroot = '/repo'
	assert g.c_source_file_is_in_vlib('/cache/builtin.vh')
	assert g.c_source_file_is_in_vlib('/repo/vlib/builtin/array.v')
	assert !g.c_source_file_is_in_vlib('/cache/user.vh')
	assert !g.c_source_file_is_in_vlib('/repo/project/user.v')
}

fn test_relative_vlib_sources_keep_their_native_helper_declarations() {
	previous := os.getwd()
	root := os.real_path(@VMODROOT)
	os.chdir(root)!
	defer {
		os.chdir(previous) or {}
	}
	mut a := flat.FlatAst.new()
	a.cached_header_sources['cache/os.vh'] = 'vlib/os/os_nix.c.v'
	mut g := FlatGen.new()
	g.a = &a
	g.compiler_vroot = root
	source := 'vlib/os/os_nix.c.v'
	g.files_with_c_includes[source] = true
	g.mods_with_c_includes['os'] = true
	assert g.c_source_file_is_in_vlib(source)
	assert g.c_source_file_is_in_vlib('./' + source)
	assert g.c_source_file_is_in_vlib('cache/os.vh')
	assert !g.c_source_file_is_in_vlib('cmd/v/v.v')
	for name in ['v_os_exec_capture_start', 'v_os_execute_capture_start',
		'v_os_exec_capture_input_start'] {
		assert g.should_emit_c_extern_decl_from_file(name, source, 'os'), name
	}
	os.chdir(os.join_path(root, 'vlib', 'os'))!
	assert !g.c_source_file_is_in_vlib('')
}

fn test_vlib_assembled_from_links_classifies_both_spellings() {
	$if windows {
		return
	}
	base := os.real_path(os.join_path(os.vtmp_dir(), 'vlib_link_membership_${os.getpid()}'))
	os.rmdir_all(base) or {}
	defer {
		os.rmdir_all(base) or {}
	}
	library := os.join_path(base, 'library')
	staged := os.join_path(base, 'staged')
	copy := os.join_path(base, 'copy')
	for dir in [os.join_path(library, 'vlib', 'os'), os.join_path(library, 'vlib', 'term', 'termios'),
		os.join_path(staged, 'vlib'), os.join_path(copy, 'vlib', 'os')] {
		os.mkdir_all(dir) or { panic(err) }
	}
	for file in [os.join_path(library, 'vlib', 'os', 'os.c.v'),
		os.join_path(library, 'vlib', 'term', 'termios', 'termios_nix.c.v'),
		os.join_path(copy, 'vlib', 'os', 'os.c.v'), os.join_path(base, 'user.v')] {
		os.write_file(file, 'module x\n') or { panic(err) }
	}
	// Like a staged runtime: the vlib folder is real, its modules are links.
	for name in ['os', 'term'] {
		os.symlink(os.join_path(library, 'vlib', name), os.join_path(staged, 'vlib', name)) or {
			panic(err)
		}
	}
	mut a := flat.FlatAst.new()
	mut g := FlatGen.new()
	g.a = &a
	// The source is spelled through the link, the root is the link target's.
	g.compiler_vroot = library
	assert g.c_source_file_is_in_vlib('${staged}/vlib/os/os.c.v')
	assert g.core_native_header_is_redeclared('${staged}/vlib/term/termios/termios_nix.c.v',
		'<termios.h>')
	// The source is the link target, the root is the staged one.
	g.compiler_vroot = staged
	assert g.c_source_file_is_in_vlib('${library}/vlib/os/os.c.v')
	assert g.core_native_header_is_redeclared('${library}/vlib/term/termios/termios_nix.c.v',
		'<termios.h>')
	// An equally named file of another vlib is not the compiler's.
	assert !g.c_source_file_is_in_vlib('${copy}/vlib/os/os.c.v')
	assert !g.c_source_file_is_in_vlib('${base}/user.v')
	assert !g.c_source_file_is_in_vlib('${copy}/vlib/missing.v')
	assert (vlib_relative_source_path(staged, '${library}/vlib/os/os.c.v') or { '' }) == 'os/os.c.v'
	// A suffix that climbs out of a vlib can resolve both spellings to an
	// application file; that does not make it part of the compiler's vlib.
	app := os.join_path(base, 'app')
	os.mkdir_all(os.join_path(app, 'vlib')) or { panic(err) }
	os.write_file(os.join_path(app, 'main.c.v'), 'module main\n') or { panic(err) }
	g.compiler_vroot = library
	assert os.real_path('${library}/vlib/../../app/main.c.v') == os.real_path('${app}/main.c.v')
	assert !g.c_source_file_is_in_vlib('${app}/vlib/../../app/main.c.v')
	assert !g.c_source_file_is_in_vlib('${app}/vlib/./../../app/main.c.v')
	assert vlib_relative_source_path(library, '${app}/vlib/../../app/main.c.v') == none
}

fn test_cache_declaration_references_ignore_literals_and_comments() {
	mut g := FlatGen.new()
	g.cache_collect_declaration_refs('needed("quoted \\\" ignored", \'x\'); /* hidden */ // hidden_too\nother_2;')
	assert g.cache_decl_refs['needed']
	assert g.cache_decl_refs['other_2']
	for name in ['quoted', 'ignored', 'x', 'hidden', 'hidden_too'] {
		assert !g.cache_decl_refs[name], name
	}
}

fn test_cache_declarations_include_nested_payloads_and_recursive_fields() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('sample.Parent')] = [types.StructField{
		name: 'callback'
		typ:  tc.intern_type_reference(types.Type(types.FnType{
			params:      [types.FnParam{
				typ: &types.Type(types.Map{
					key_type:   &types.Type(types.string_)
					value_type: &types.Type(types.OptionType{
						base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Child') })
					})
				})
			}]
			return_type: &types.Type(types.void_)
		}))
	}]
	tc.structs[flat.source_type_id('sample.Child')] = [types.StructField{
		name: 'parent'
		typ:  tc.intern_type_reference(types.Type(types.Pointer{
			base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Parent') })
		}))
	}]
	tc.structs[flat.source_type_id('sample.Unused')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.cache_decl_demand = true
	mut seen := map[u32]bool{}
	g.cache_require_declaration_type(types.Struct{ name_id: flat.source_type_id('sample.Parent') }, mut seen)
	names := g.c_struct_decl_names()
	assert 'sample.Parent' in names
	assert 'sample.Child' in names
	assert 'sample.Unused' !in names
}

fn test_cache_demand_keeps_fixed_array_alias_element_layouts() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('sample.Box')] = []types.StructField{}
	tc.structs[flat.source_type_id('sample.Unused')] = []types.StructField{}
	tc.type_aliases.set_id(flat.source_type_id('sample.Boxes'), flat.source_type_id('[2]sample.Box'))
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.cache_decl_demand = true
	g.finish_cache_declaration_demand('')
	names := g.c_struct_decl_names()
	assert 'sample.Box' in names, names.str()
	assert 'sample.Unused' !in names, names.str()
}

fn test_cache_demand_keeps_shared_wrapper_payload_layouts() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('sample.Box')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('sample.Box')] = 'sample'
	tc.structs[flat.source_type_id('sample.Unused')] = []types.StructField{}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.cache_decl_demand = true
	g.register_shared_type_name(flat.source_type_id('sample.Box'), 'sample')
	g.finish_cache_declaration_demand('')
	names := g.c_struct_decl_names()
	assert 'sample.Box' in names, names.str()
	assert 'sample.Unused' !in names, names.str()
}

fn test_cache_map_key_helpers_follow_their_builtin_prototypes() {
	mut a := flat.FlatAst.new()
	file_id := a.add_val(.file, 'builtin.vh')
	module_id := a.add_val(.module_decl, 'builtin')
	fn_id := a.add_node(flat.Node{
		kind:   .fn_decl
		value:  'fast_string_eq'
		typ:    flat.source_type_bool
		is_mut: true
	})
	mut tc := types.TypeChecker.new(&a)
	tc.fn_ret_types['fast_string_eq'] = types.bool_
	for demand in [false, true] {
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.top_level_node_ids = [int(file_id), int(module_id), int(fn_id)]
		g.cache_decl_demand = demand
		g.fixed_array_map_key_types['Array_fixed_string_2'] = types.ArrayFixed{
			elem_type: types.Type(types.string_)
			len:       2
		}
		g.gen_pre_body_support_declarations()
		source := g.sb.str()
		prototype := source.index('bool fast_string_eq(') or { panic(source) }
		definition := source.index('static u64 Array_fixed_string_2_map_key_hash(void* pkey) {') or {
			panic(source)
		}
		assert prototype < definition, source
		assert source.contains('fast_string_eq((*left)[i], (*right)[i])'), source
	}
}

fn test_cache_signature_collection_omits_unused_function_payloads() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('sample.Used')] = []types.StructField{}
	tc.structs[flat.source_type_id('sample.Unused')] = []types.StructField{}
	tc.fn_ret_types['sample.used'] = types.OptionType{
		base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Used') })
	}
	tc.fn_ret_types['sample.unused'] = types.OptionType{
		base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Unused') })
	}
	tc.fn_type_modules['sample.used'] = 'sample'
	tc.fn_type_modules['sample.unused'] = 'sample'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.cache_decl_demand = true
	g.cache_decl_refs['sample__used'] = true
	g.collect_checker_declaration_signature_types()
	payloads := g.needed_optional_types.values()
	assert 'sample__Used' in payloads, payloads.str()
	assert 'sample__Unused' !in payloads, payloads.str()
}

fn test_cache_support_demand_collects_enum_and_lifecycle_callees() {
	mut a := flat.FlatAst.new()
	file_id := a.add_node(flat.Node{ kind: .file, value: 'sample.vh' })
	module_id := a.add_node(flat.Node{ kind: .module_decl, value: 'sample' })
	field_id := a.add_node(flat.Node{ kind: .field_decl, value: 'ready' })
	start := a.children.len
	a.children << field_id
	enum_id := a.add_node(flat.Node{
		kind:           .enum_decl
		value:          'Mode'
		children_start: i32(start)
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	tc.enum_names[flat.source_type_id('sample.Mode')] = true
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.top_level_node_ids = [int(file_id), int(module_id), int(enum_id)]
	g.cache_decl_demand = true
	g.module_init_fns = ['sample__init']
	g.module_init_fn_modules['sample__init'] = 'sample'
	g.module_cleanup_fns = ['sample__cleanup']
	g.module_cleanup_fn_modules['sample__cleanup'] = 'sample'
	// Cover both generating the bodies and collecting already prepared bodies.
	for _ in 0 .. 2 {
		g.cache_decl_refs.clear()
		g.cache_collect_support_declaration_refs()
		for callee in ['strconv__format_int', 'sample__init', 'sample__cleanup'] {
			assert g.cache_decl_refs[callee], callee
		}
		assert g.parallel_enum_str_defs.contains('string sample__Mode__autostr(')
		assert g.parallel_init_defs.contains('void _vinit(')
		assert g.parallel_init_defs.contains('void _vcleanup(')
	}
}

fn test_cache_demand_keeps_unused_constant_wrappers_and_their_field_graph_out() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('sample.Used')] = []types.StructField{}
	tc.structs[flat.source_type_id('sample.Unused')] = [types.StructField{
		name: 'child'
		typ:  types.Struct{ name_id: flat.source_type_id('sample.UnusedChild') }
	}]
	tc.structs[flat.source_type_id('sample.UnusedChild')] = [types.StructField{
		name: 'parent'
		typ:  types.Pointer{ base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Unused') }) }
	}]
	tc.const_types['sample.used'] = types.OptionType{
		base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Used') })
	}
	tc.const_types['sample.unused'] = types.OptionType{
		base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Unused') })
	}
	tc.const_types['sample.unused_result'] = types.ResultType{
		base_type: &types.Type(types.Struct{ name_id: flat.source_type_id('sample.Unused') })
	}
	// A constant and a function can share a V name but use different C symbols.
	tc.fn_ret_types['sample.used'] = types.int_
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	for name, typ in tc.const_types {
		g.const_modules[name] = 'sample'
		cname := g.const_ident_c_name(name)
		g.cache_const_declarations[cname] = 'extern ${tc.c_type(typ)} ${cname};'
	}
	// Preparation discovers all cached signatures before body demand is known.
	g.collect_checker_declaration_signature_types()
	assert 'sample__Unused' in g.needed_optional_types.values()
	g.cache_decl_demand = true
	g.cache_decl_refs[g.const_ident_c_name('sample.used')] = true
	g.finish_cache_declaration_demand('')
	payloads := g.needed_optional_types.values()
	assert 'sample__Used' in payloads, payloads.str()
	assert 'sample__Unused' !in payloads, payloads.str()
	names := g.c_struct_decl_names()
	assert 'sample.Used' in names, names.str()
	assert 'sample.Unused' !in names, names.str()
	assert 'sample.UnusedChild' !in names, names.str()
}

fn test_cache_inline_helpers_keep_transitive_and_macro_references() {
	source := 'static inline int leaf() { return 7; }
static inline int called() {
	/* } */ const char* text = "{ unused }";
	return leaf();
}
static inline int unused() { return 9; }
#define chosen() called()
int main() { return chosen(); }
'
	pruned := cache_prune_generated_support(source)
	assert pruned.contains('static inline int leaf()'), pruned
	assert pruned.contains('static inline int called()'), pruned
	assert !pruned.contains('static inline int unused()'), pruned
	assert pruned.contains('"{ unused }"'), pruned
	assert pruned.contains('#define chosen() called()'), pruned
}

fn test_cache_inline_helpers_preserve_conditional_definitions() {
	source := 'static inline int native() { return 1; }
static inline int portable() { return 2; }
#ifdef NATIVE
static inline int selected() { return native(); }
#else
static inline int selected() { return portable(); }
#endif
static inline int unused() { return 3; }
int main() { return selected(); }
'
	pruned := cache_prune_generated_support(source)
	for name in ['native', 'portable', 'selected'] {
		assert pruned.contains('static inline int ${name}()'), pruned
	}
	assert !pruned.contains('static inline int unused()'), pruned
	assert pruned.contains('#ifdef NATIVE'), pruned
	assert pruned.contains('#else'), pruned
	assert pruned.contains('#endif'), pruned
}

fn test_cache_generated_support_keeps_only_reached_literal_storage() {
	source := 'static const string _v3_lit_used = {"used", 4, 1};
static const string _v3_lit_unused = {"unused", 6, 1};
static string _v3_lit_direct = {"direct", 6, 1};
static inline string used() { return _v3_lit_used; }
static inline string unused() { return _v3_lit_unused; }
int main() { println("_v3_lit_unused"); println(_v3_lit_direct); println(used()); }
'
	pruned := cache_prune_generated_support(source)
	assert pruned.contains('static const string _v3_lit_used'), pruned
	assert pruned.contains('static string _v3_lit_direct'), pruned
	assert !pruned.contains('static const string _v3_lit_unused'), pruned
	assert !pruned.contains('static inline string unused()'), pruned
	assert pruned.contains('println("_v3_lit_unused")'), pruned
}

fn test_zstd_cache_header_keeps_public_declarations_without_implementation() ! {
	source := os.read_file(os.join_path(@VEXEROOT, 'thirdparty', 'zstd', 'zstd.c'))!
	header := c_zstd_cache_header(source)
	assert header.contains('ZSTD_compress(')
	assert header.contains('ZSTD_decompress(')
	assert header.contains('ZSTD_ErrorCode')
	assert !header.contains('start inlining common/zstd_common.c')
	assert !header.contains('ZSTD_compressBlock_internal')
	assert c_zstd_cache_header('not an amalgamation') == ''
}

fn test_exported_script_preserves_process_arguments() {
	root := os.join_path(os.vtmp_dir(), 'exported_script_args_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	script := os.join_path(root, 'script.v')
	executable := os.join_path(root, 'script')
	os.write_file(script, "import os\n
@[export: 'script_callback']
fn script_callback() int { return os.args.len }
assert os.args.len == 3
assert script_callback() == 3
assert os.args[1..] == ['alpha', 'beta']
println(os.args[1..].join(','))\n")!
	mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-cc', @CCOMPILER]
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	compiled := os.exec([...args, '-o', executable, script])
	assert compiled.exit_code == 0, compiled.output
	run := os.exec([executable, 'alpha', 'beta'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'alpha,beta'
}

fn test_no_main_initializer_linkage_matches_module_split() {
	for split in [false, true] {
		mut a := flat.FlatAst.new()
		a.export_fn_names['builtin.probe'] = 'probe'
		mut tc := types.TypeChecker.new(&a)
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.set_cache_split(split)
		g.set_suppress_main(true)
		g.forward_decls()
		g.gen_no_main_runtime_init_caller()
		source := g.sb.str()
		storage := if split { '' } else { 'static ' }
		assert source.contains('${storage}void _vno_main_init_caller(void);')
		assert source.contains('${storage}void _vno_main_init_caller(void) {')
		assert source.contains('static bool _v3_no_main_initialized = false;')
		if split {
			assert !source.contains('static void _vno_main_init_caller')
		}
	}
}

fn test_cached_no_main_initializer_links_across_export_units() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'no_main_cache_init_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut a := flat.FlatAst.new()
	a.export_fn_names['builtin.probe'] = 'probe'
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.set_cache_split(true)
	g.set_suppress_main(true)
	g.forward_decls()
	g.gen_no_main_runtime_init_caller()
	source := g.sb.str()
	marker := source.index('/* V3CACHE_MODULE main */') or { panic('missing main unit') }
	declarations := '#include <stdbool.h>\n' + source[..marker]
	export_file := os.join_path(root, 'export.c')
	main_file := os.join_path(root, 'main.c')
	os.write_file(export_file, declarations + 'int probe(void) { _vno_main_init_caller(); return 42; }\n')!
	os.write_file(main_file, declarations + source[marker..] +
		'int probe(void);\nint main(void) { return probe() == 42 ? 0 : 1; }\n')!
	executable := os.join_path(root, 'probe')
	result := os.exec(['cc', '-o', executable, export_file, main_file])
	assert result.exit_code == 0, result.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
}

fn test_cached_initializer_waits_for_arguments_only_in_executables() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_init_readiness_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	modes := ['executable', 'object', 'suppressed', 'shared', 'no_main', 'postinclude']
	// Each fixture's generated implementation uses the same runtime symbols.
	names := ['g_main_argv', 'init_calls', '_vinit', '_vno_main_init_caller', '_v3_no_main_initialized']
	mut sources := ['#include <stdbool.h>', '#include <stdio.h>']
	mut checks := []string{cap: modes.len}
	for mode in modes {
		mut a := flat.FlatAst.new()
		if mode == 'no_main' {
			a.add_node(flat.Node{
				kind:  .module_decl
				value: 'no_main'
			})
		}
		mut tc := types.TypeChecker.new(&a)
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.has_builtins = true
		g.set_cache_split(true)
		g.set_object_file_mode(mode == 'object')
		g.set_suppress_main(mode == 'suppressed')
		g.set_shared(mode == 'shared')
		if mode == 'postinclude' {
			g.postinclude_directives << '#include "native_main.h"'
		}
		// Request runtime initialization; the C fixture supplies its counter.
		g.module_init_fns << 'probe_init'
		g.gen_no_main_runtime_init_caller()
		params := if mode == 'shared' { 'int argc, char** argv' } else { 'void' }
		before_main := if mode == 'executable' { 0 } else { 1 }
		sources << names.map('#define ${it} ${it}_${mode}')
		sources << 'static void* g_main_argv;
static int init_calls;
static void _vinit(${params}) { init_calls++; }
' + g.sb.str() + '
static int check_${mode}(void) {
	if (g_main_argv != NULL || init_calls != 0) { return 3; }
	_vno_main_init_caller();
	if (init_calls != ${before_main}) { return 1; }
	char* argv[] = {"probe", 0};
	g_main_argv = argv;
	_vno_main_init_caller();
	_vno_main_init_caller();
	return init_calls == 1 ? 0 : 2;
}
'
		sources << names.map('#undef ${it}')
		checks << '	status = check_${mode}();
	if (status != 0) {
		fprintf(stderr, "${mode}: %d\\n", status);
		return status;
	}'
	}
	// The renamed symbols give each mode its own zero-initialized state.
	sources << 'int main(void) {
	int status;
${checks.join('\n')}
	return 0;
}
'
	c_file := os.join_path(root, 'readiness.c')
	executable := os.join_path(root, 'readiness')
	os.write_file(c_file, sources.join('\n'))!
	compiled := os.exec(['cc', '-o', executable, c_file])
	assert compiled.exit_code == 0, compiled.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
}
