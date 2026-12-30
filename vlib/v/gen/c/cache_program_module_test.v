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
	_, _, _, program_modules := g.fn_gen_selection_info()
	assert !program_modules['builtin']
}

fn test_synthesized_helpers_follow_the_requesting_file_scope() {
	mut a := flat.FlatAst.new()
	mut g := FlatGen.new()
	g.a = &a
	g.set_cache_program_files(&a, ['main.v'])
	for helper in ['__v_sum_eq_reflection__Type', '__v_default_clone_reflection__Type'] {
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
	helper := '__v_autostr_reflection__Type'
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
	for helper in ['__v_sum_eq_reflection__Type', '__v_autostr_reflection__Type',
		'__v_default_clone_reflection__Type'] {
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
	.global v_cache_imported_asm_value
	v_cache_imported_asm_value:
	.quad 35
}
pub fn value() i64 {
	mut result := i64(0)
	asm amd64 {
		mov result, [rip + v_cache_imported_asm_value]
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
	.global v_cache_main_asm_value
	v_cache_main_asm_value:
	.quad ${value}
}
fn main() {
	mut result := i64(0)
	asm amd64 {
		mov result, [rip + v_cache_main_asm_value]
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
			'multi_return_i64_string': '__Vo'
			'multi_return_u64_bool':   '__Vr'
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
		wrapper := if is_result { '__Vr' } else { '__Vo' }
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
	source := 'static const string _v_lit_used = {"used", 4, 1};
static const string _v_lit_unused = {"unused", 6, 1};
static string _v_lit_direct = {"direct", 6, 1};
static inline string used() { return _v_lit_used; }
static inline string unused() { return _v_lit_unused; }
int main() { println("_v_lit_unused"); println(_v_lit_direct); println(used()); }
'
	pruned := cache_prune_generated_support(source)
	assert pruned.contains('static const string _v_lit_used'), pruned
	assert pruned.contains('static string _v_lit_direct'), pruned
	assert !pruned.contains('static const string _v_lit_unused'), pruned
	assert !pruned.contains('static inline string unused()'), pruned
	assert pruned.contains('println("_v_lit_unused")'), pruned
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
		assert source.contains('static bool _v_no_main_initialized = false;')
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
	names := ['g_main_argv', 'init_calls', '_vinit', '_vno_main_init_caller', '_v_no_main_initialized']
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

fn if_expr_chain_node(mut a flat.FlatAst, kind flat.NodeKind, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		children_start: i32(start)
		children_count: i32(children.len)
	})
}

fn if_expr_chain_gen(depth int) (&FlatGen, flat.NodeId) {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	condition := ast.add_node(flat.Node{ kind: .bool_literal, value: 'false' })
	one := ast.add_node(flat.Node{ kind: .int_literal, value: '1' })
	mut tail := ast.add_node(flat.Node{ kind: .int_literal, value: '0' })
	for _ in 0 .. depth {
		then_expr := if_expr_chain_node(mut ast, .expr_stmt, [one])
		then_block := if_expr_chain_node(mut ast, .block, [then_expr])
		else_expr := if_expr_chain_node(mut ast, .expr_stmt, [tail])
		else_block := if_expr_chain_node(mut ast, .block, [else_expr])
		tail = if_expr_chain_node(mut ast, .if_expr, [condition, then_block, else_block])
	}
	return &g, tail
}

fn test_if_expression_chain_preserves_nested_ternaries() {
	mut g, root := if_expr_chain_gen(2)
	g.gen_expr(root)
	assert g.sb.str() == '(false ? 1 : (false ? 1 : 0))'
}

fn test_if_expression_chain_handles_deep_type_name_dispatch() {
	depth := 8192
	mut g, root := if_expr_chain_gen(depth)
	g.gen_expr(root)
	code := g.sb.str()
	assert code.count('?') == depth
	assert code.count('(') == code.count(')')
}

fn test_if_expression_chain_keeps_expression_overrides() {
	for callback in [false, true] {
		mut g, root := if_expr_chain_gen(2)
		node := g.a.nodes[int(root)]
		else_block := g.a.child_node(&node, 2)
		tail := g.a.child_node(else_block, 0)
		inner := g.a.child(tail, 0)
		if callback {
			g.callback_target_overrides[int(inner)] = '7'
		} else {
			g.assert_expr_overrides[int(inner)] = '7'
		}
		g.gen_expr(root)
		assert g.sb.str() == '(false ? 1 : 7)'
	}
}

// if_stmt_chain_gen builds `if false { 0 } else if false { 1 } ... else { break }`
// with `links` `else if` links.
fn if_stmt_chain_gen(links int) (&FlatGen, flat.NodeId) {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.loop_defer_starts << 0
	condition := ast.add_node(flat.Node{ kind: .bool_literal, value: 'false' })
	exit := ast.add_node(flat.Node{ kind: .break_stmt })
	mut tail := if_expr_chain_node(mut ast, .block, [exit])
	for i := links; i >= 0; i-- {
		marker := ast.add_node(flat.Node{ kind: .int_literal, value: '${i}' })
		then_expr := if_expr_chain_node(mut ast, .expr_stmt, [marker])
		then_block := if_expr_chain_node(mut ast, .block, [then_expr])
		tail = if_expr_chain_node(mut ast, .if_expr, [condition, then_block, tail])
	}
	return &g, tail
}

fn test_if_stmt_chain_nests_up_to_the_limit() {
	mut g, root := if_stmt_chain_gen(max_nested_else_if_arms)
	g.gen_if(g.a.node(root))
	code := g.sb.str()
	assert code.count('} else if (false) {') == max_nested_else_if_arms
	assert !code.contains('goto ')
}

// MSVC nests every `else if` and fails with C1026 on long chains (dense matches).
fn test_long_if_stmt_chain_is_emitted_flat() {
	links := 5000
	mut g, root := if_stmt_chain_gen(links)
	g.gen_if(g.a.node(root))
	code := g.sb.str()
	assert !code.contains('else if')
	assert code.count('if (false) {') == links + 1
	assert code.count('goto __v_if_chain_end_0;') == links + 1
	assert code.index('\t0;\n') or { -1 } < code.index('\t${links};\n') or { -1 }
	assert code.ends_with('} else {\n\tbreak;\n}\n__v_if_chain_end_0: {}\n'), code#[-200..]
}

fn stmt_test_node(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		value:          value
		children_start: i32(start)
		children_count: flat.child_count(children.len)
	})
}

fn stmt_test_prefix(mut a flat.FlatAst, op flat.Op, child flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << child
	return a.add_node(flat.Node{
		kind:           .prefix
		op:             op
		children_start: i32(start)
		children_count: 1
	})
}

fn test_inline_asm_quoted_label_references_drop_v_quotes() {
	assert lower_c_inline_asm_template("jz '1f'", 'amd64', map[string]bool{}, false) == 'jz 1f'
	assert lower_c_inline_asm_template("jnz '23b'", 'amd64', map[string]bool{}, false) == 'jnz 23b'
	assert lower_c_inline_asm_template("call 'named_target'", 'amd64', map[string]bool{}, false) == 'call named_target'
	assert lower_c_inline_asm_template("jmp 'next_block'", 'i386', map[string]bool{}, false) == 'jmp next_block'
	assert lower_c_inline_asm_template("jmp 'x'", 'amd64', map[string]bool{}, false) == 'jmp x'
}

fn test_inline_asm_quoted_numbered_operands_drop_v_quotes() {
	assert lower_c_inline_asm_template("lock cmpxchgq '%1', '%2'", 'amd64', map[string]bool{}, true) == 'lock cmpxchgq %2, %1'
}

fn test_inline_asm_character_tokens_use_assembly_quotes() {
	aliases := map[string]bool{}
	assert lower_c_inline_asm_template('mov rax, `A`', 'amd64', aliases, false) == "mov \$'A', %rax"
	assert lower_c_inline_asm_template('mov rax, `,`', 'amd64', aliases, false) == "mov \$',', %rax"
	assert lower_c_inline_asm_template('mov eax, `A`', 'i386', aliases, false) == "mov \$'A', %eax"
	assert lower_c_inline_asm_template('.byte `A`', 'amd64', aliases, false) == ".byte 'A'"
	assert lower_c_inline_asm_template('mov x0, `A`', 'arm64', aliases, false) == "mov x0, 'A'"
	assert lower_c_inline_asm_template('mov x0, `A`', 'aarch64', aliases, false) == "mov x0, 'A'"
	assert lower_c_inline_asm_intel_template('mov rax, `A`', aliases, false) == "mov rax, 'A'"
}

fn test_inline_asm_aarch64_alias_uses_arm64_operand_lowering() {
	aliases := {
		'data':         true
		'raw_metadata': true
		'address':      true
	}
	assert lower_c_inline_asm_template('ldp data, raw_metadata, [address]', 'aarch64',
		aliases, true) == 'ldp %[data], %[raw_metadata], [%[address]]'
	assert lower_c_inline_asm_template('add data, data, 1', 'aarch64', aliases, true) ==
		'add %[data], %[data], #1'
}

fn test_inline_asm_riscv64_preserves_operand_order_and_registers() {
	aliases := {
		'value': true
		'input': true
	}
	for arch in ['rv64', 'riscv64'] {
		assert lower_c_inline_asm_template('addi value, input, 5', arch, aliases, true) ==
			'addi %[value], %[input], 5'
		assert lower_c_inline_asm_template('fadd.d f0, f1, f31', arch, aliases, true) ==
			'fadd.d f0, f1, f31'
		assert lower_c_inline_asm_template("add '%0', '%1', '%2'", arch, aliases, true) ==
			'add %0, %1, %2'
		assert lower_c_inline_asm_template("beq zero, zero, '1f'", arch, aliases, true) ==
			'beq zero, zero, 1f'
	}
}

fn test_inline_asm_riscv64_lowers_memory_operands() {
	aliases := {
		'address': true
	}
	for arch in ['rv64', 'riscv64'] {
		assert lower_c_inline_asm_template('sd t0, [address]', arch, aliases, true) ==
			'sd t0, (%[address])'
		assert lower_c_inline_asm_template('ld t0, [address + 8]', arch, aliases, true) ==
			'ld t0, 8(%[address])'
		assert lower_c_inline_asm_template('ld t0, [address + -8]', arch, aliases, true) ==
			'ld t0, -8(%[address])'
	}
}

fn test_inline_asm_x86_addresses_preserve_unscaled_indexes() {
	aliases := map[string]bool{}
	assert lower_c_inline_asm_template('mov rax, [rbx + rcx + 8]', 'amd64', aliases, false) == 'mov 8(%rbx, %rcx, 1), %rax'
	assert lower_c_inline_asm_template('mov eax, [ebx + ecx + 4]', 'i386', aliases, false) == 'mov 4(%ebx, %ecx, 1), %eax'
	assert lower_c_inline_asm_template('lea rax, [rip + named_target]', 'amd64', aliases, false) == 'lea named_target(%rip), %rax'
}

fn test_inline_asm_i386_uses_x86_att_operand_lowering() {
	aliases := map[string]bool{}
	assert lower_c_inline_asm_template('mov eax, ebx', 'i386', aliases, false) == 'mov %ebx, %eax'
	assert lower_c_inline_asm_template('mov eax, 7', 'i386', aliases, false) == 'mov \$7, %eax'
	assert lower_c_inline_asm_template('mov eax, [ebx + ecx*4 + 8]', 'i386', aliases, false) == 'mov 8(%ebx, %ecx, 4), %eax'
}

fn test_inline_asm_x86_register_branch_targets_are_indirect() {
	aliases := {
		'callback': true
	}
	assert lower_c_inline_asm_template('call rax', 'amd64', aliases, false) == 'call *%rax'
	assert lower_c_inline_asm_template('call rax', 'amd64', aliases, true) == 'call *%%rax'
	assert lower_c_inline_asm_template('jmp callback', 'amd64', aliases, true) == 'jmp *%[callback]'
	assert lower_c_inline_asm_template('jmp eax', 'i386', aliases, false) == 'jmp *%eax'
	assert lower_c_inline_asm_template("call 'named_target'", 'amd64', aliases, false) == 'call named_target'
}

fn test_inline_asm_directional_numeric_labels_use_gnu_order() {
	aliases := map[string]bool{}
	assert lower_c_inline_asm_template('jmp b1', 'amd64', aliases, false) == 'jmp 1b'
	assert lower_c_inline_asm_template('jnz f42', 'amd64', aliases, false) == 'jnz 42f'
	assert lower_c_inline_asm_intel_template('jmp b3', aliases, false) == 'jmp 3b'
}

fn test_inline_asm_block_comments_do_not_create_operand_sections() {
	source := 'mov rax, "/* ; quoted */"
/* outer ; /* nested ; */ still a comment ; */
mov rbx, "// ; quoted"
// line comment ;
; +r (value)'
	clean := strip_c_inline_asm_comments(source)
	assert clean.contains('"/* ; quoted */"')
	assert clean.contains('"// ; quoted"')
	assert !clean.contains('outer')
	assert !clean.contains('line comment')
	sections := split_c_inline_asm_sections(clean)
	assert sections.len == 2
	assert sections[0].split_into_lines().filter(it.trim_space().len > 0) == [
		'mov rax, "/* ; quoted */"',
		'mov rbx, "// ; quoted"',
	]
	assert sections[1].trim_space() == '+r (value)'
}

fn test_lowered_storage_dereference_prefers_annotated_pointer_type() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	pointer_type := types.Type(types.Pointer{
		base_type: &types.Type(types.int_)
	})
	value_id := stmt_test_node(mut a, .ident, 'value', [])
	tc.register_synth_type(value_id, pointer_type)
	children_start := a.children.len
	a.children << value_id
	deref_id := a.add_node(flat.Node{
		kind:           .prefix
		op:             .mul
		typ:            flat.source_type_id('&int')
		children_start: i32(children_start)
		children_count: 1
	})

	actual := g.usable_expr_type(deref_id)
	assert actual is types.Pointer
	if actual is types.Pointer {
		assert *actual.base_type == types.Type(types.int_)
	}
}

fn test_primitive_fixed_array_zero_initializer_is_compact() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc

	large := types.ArrayFixed{
		elem_type: &types.Type(types.u8_)
		len:       65536
	}
	assert g.empty_fixed_array_initializer_string(large) == '{0}'

	nested := types.ArrayFixed{
		elem_type: &types.Type(types.ArrayFixed{
			elem_type: &types.Type(types.i32_)
			len:       32
		})
		len:       32
	}
	assert g.empty_fixed_array_initializer_string(nested) == '{0}'

	dynamic_arrays := types.ArrayFixed{
		elem_type: &types.Type(types.Array{
			elem_type: &types.Type(types.int_)
		})
		len:       2
	}
	dynamic_init := g.empty_fixed_array_initializer_string(dynamic_arrays)
	assert dynamic_init.count('__new_array_noscan(') == 2
}

fn test_fixed_array_optional_abi_conversions_use_memcpy() {
	fixed := types.Type(types.ArrayFixed{
		elem_type: &types.Type(types.int_)
		len:       2
	})
	mut forward_gen := FlatGen.new()
	forward := forward_gen.optional_forward_return_abi_wrap_expr('__Vo_source', '__Vo_destination', fixed, 'source()')
	assert forward.contains('if (_t1.ok) { memcpy(_t2.value, _t1.value, sizeof(_t2.value)); }'), forward
	assert !forward.contains('.value = _t1.value'), forward
}

fn test_ownership_recursive_drop_helpers_deduplicate_emitted_c_symbol() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	// Distinct logical ownership keys can refer to the same runtime struct after
	// lifetime erasure. Only one C helper definition may be emitted for it.
	g.recursive_drop_helpers[ownership_drop_expansion_key(types.Type(types.Struct{
		name_id: flat.source_type_id("pkg.Sink['p,'s,Writer]")
	}))] = flat.source_type_id('pkg.Sink[Writer]')
	g.recursive_drop_helpers[ownership_drop_expansion_key(types.Type(types.Struct{
		name_id: flat.source_type_id("pkg.Sink['s,'s,Writer]")
	}))] = flat.source_type_id('pkg.Sink[Writer]')
	g.gen_ownership_recursive_drop_helpers()
	assert g.sb.str().count('static void __v_ownership_drop_pkg__Sink_Writer(') == 1
}

fn test_usable_resolved_sum_type_requires_exact_qualified_name() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.sum_types.set(flat.source_type_id('bar.Result'), ['bar.Failed', 'bar.Ok'])
	tc.sum_types.set(flat.source_type_id('foo.Choice'), ['foo.Left', 'foo.Right'])
	mut g := FlatGen.new()
	g.tc = &tc
	g.precompute_sum_name_lookup()

	preserved := g.usable_resolved_sum_type(types.Type(types.Struct{
		name_id: flat.source_type_id('foo.Result')
	}))
	assert preserved is types.Struct
	if preserved is types.Struct {
		assert preserved.name() == 'foo.Result'
	}

	exact := g.usable_resolved_sum_type(types.Type(types.Struct{
		name_id: flat.source_type_id('foo.Choice')
	}))
	assert exact is types.SumType
	if exact is types.SumType {
		assert exact.name() == 'foo.Choice'
	}
}

fn test_fixed_array_address_to_byte_pointer_decl_uses_data_pointer() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	fixed_type := types.Type(types.ArrayFixed{
		elem_type: &types.Type(types.u8_)
		len:       2
	})
	byte_pointer := types.Type(types.Pointer{
		base_type: &types.Type(types.u8_)
	})
	tc.push_scope()
	tc.cur_scope.insert_id(flat.source_type_id('buf'), 'buf', fixed_type)
	buf_id := stmt_test_node(mut a, .ident, 'buf', [])
	rhs_id := stmt_test_prefix(mut a, .amp, buf_id)
	g.gen_decl_init_expr(rhs_id, a.nodes[int(rhs_id)], byte_pointer, 'u8*', true, '')
	assert g.sb.str() == '((u8*)(buf))'
	fixed_pointer := types.Type(types.Pointer{
		base_type: types.new_type_reference(fixed_type)
	})
	mut assign_gen := FlatGen.new()
	assign_gen.a = &a
	assign_gen.tc = &tc
	p_id := stmt_test_node(mut a, .ident, 'p', [])
	assert assign_gen.gen_fixed_array_address_to_byte_pointer_assign(p_id, rhs_id, byte_pointer, fixed_pointer)
	assert assign_gen.sb.str() == 'p = ((u8*)(buf));\n'
	int_fixed_type := types.Type(types.ArrayFixed{
		elem_type: &types.Type(types.i32_)
		len:       2
	})
	tc.cur_scope.insert_id(flat.source_type_id('int_buf'), 'int_buf', int_fixed_type)
	int_buf_id := stmt_test_node(mut a, .ident, 'int_buf', [])
	int_rhs_id := stmt_test_prefix(mut a, .amp, int_buf_id)
	int_fixed_pointer := types.Type(types.Pointer{
		base_type: types.new_type_reference(int_fixed_type)
	})
	mut rejected_gen := FlatGen.new()
	rejected_gen.a = &a
	rejected_gen.tc = &tc
	assert !rejected_gen.gen_fixed_array_address_to_byte_pointer_assign(p_id, int_rhs_id, byte_pointer, int_fixed_pointer)
	assert rejected_gen.sb.str() == ''
	tc.pop_scope()
}

fn test_integer_alias_compound_division_dispatches_overloads() {
	for op in [flat.Op.div_assign, .mod_assign] {
		mut a := flat.FlatAst.new()
		lhs := stmt_test_node(mut a, .ident, 'value', [])
		rhs := stmt_test_node(mut a, .ident, 'divisor', [])
		assign := stmt_test_node(mut a, .assign, '', [lhs, rhs])
		a.nodes[int(assign)].op = op
		mut tc := types.TypeChecker.new(&a)
		alias := types.Type(types.Alias{
			name_id:   flat.source_type_id('CustomInt')
			base_type: &types.Type(types.int_)
		})
		tc.register_synth_type(lhs, alias)
		tc.register_synth_type(rhs, alias)
		method := if op == .div_assign { 'CustomInt./' } else { 'CustomInt.%' }
		tc.fn_ret_types[method] = alias
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.has_builtins = true
		g.gen_assign(a.nodes[int(assign)])
		code := g.sb.str()
		assert code.contains('value = ${g.cname(method)}(value, divisor)'), code
	}
}

fn test_mut_parameter_power_assign_uses_scalar_result_type() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	int_type := types.Type(types.int_)
	ptr_type := types.Type(types.Pointer{
		base_type: types.new_type_reference(int_type)
	})

	tc.push_scope()
	arg_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('arg'), 'arg', ptr_type)
	g.cur_param_types['arg'] = tc.intern_type_reference(ptr_type)
	g.cur_mut_params['arg'] = true
	g.cur_mut_param_owners['arg'] = arg_owner
	arg_id := stmt_test_node(mut a, .ident, 'arg', [])
	exponent_id := stmt_test_node(mut a, .int_literal, '2', [])
	children_start := a.children.len
	a.children << arg_id
	a.children << exponent_id
	g.gen_assign(flat.Node{
		kind:           .assign
		op:             .power_assign
		children_start: i32(children_start)
		children_count: 2
	})
	compact := g.sb.str().replace('\t', '').replace(' ', '').replace('\n', '')
	assert compact.contains('*arg=((i64)__v_pow_i64('), compact
	assert !compact.contains('(i64*)__v_pow_i64('), compact
	tc.pop_scope()
}

fn test_local_pointer_alias_clear_preserves_outer_branch_markers() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.tc = &tc
	ptr_type := types.Type(types.Pointer{
		base_type: &types.Type(types.int_)
	})

	tc.push_scope()
	outer_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('p'), 'p', ptr_type)
	g.declare_local_pointer_alias_source(outer_owner, 'x')
	assert g.local_pointer_alias_assignment_can_clear(outer_owner)

	tc.push_scope()
	g.enter_conditional_branch(true)
	assert !g.local_pointer_alias_assignment_can_clear(outer_owner)

	branch_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('q'), 'q', ptr_type)
	g.declare_local_pointer_alias_source(branch_owner, 'y')
	assert g.local_pointer_alias_assignment_can_clear(branch_owner)

	tc.push_scope()
	assert g.local_pointer_alias_assignment_can_clear(branch_owner)
	nested_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('r'), 'r', ptr_type)
	g.declare_local_pointer_alias_source(nested_owner, 'z')
	assert g.local_pointer_alias_assignment_can_clear(nested_owner)
	tc.pop_scope()

	g.leave_conditional_branch()
	tc.pop_scope()

	g.enter_conditional_branch(false)
	assert !g.local_pointer_alias_assignment_can_clear(outer_owner)
	g.leave_conditional_branch()

	assert g.local_pointer_alias_assignment_can_clear(outer_owner)
	tc.pop_scope()
}

fn test_fn_decl_signature_registration_preserves_call_name_aliases() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.cur_module = 'pkg'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	name := 'Widget.call'
	full_name := qualify_name_in_module(tc.cur_module, name)
	params := [types.Type(types.int_)]
	shared_flags := [true]
	g.register_fn_decl_signature(name, full_name, params, shared_flags, true, true, flat.source_type_int)
	aliases := [
		fn_decl_module_key(tc.cur_module, name),
		name,
		g.cname(name),
		'${tc.cur_module}.${name}',
		g.cname('${tc.cur_module}.${name}'),
	]
	for alias in aliases {
		assert g.fn_decl_param_types[alias] == params
		result := g.fn_decl_ret_types[alias] or { types.empty_type }
		assert voidptr(result) == voidptr(tc.parse_type(flat.source_type_id('int')))
		assert g.fn_decl_variadic[alias]
		if alias != fn_decl_module_key(tc.cur_module, name) {
			assert g.fn_decl_shared_params[alias] == shared_flags
			assert g.fn_decl_mut_receivers[alias]
		}
	}
}

fn test_signature_preparation_shares_unchanged_parameter_storage() {
	mut a := flat.FlatAst.new()
	parameter := a.add_node(flat.Node{
		kind:  .param
		value: 'value'
		typ:   flat.source_type_id('int')
	})
	body := a.add_node(flat.Node{ kind: .empty })
	a.children << parameter
	for _ in 0 .. 128 {
		a.children << body
	}
	node := flat.Node{
		kind:           .fn_decl
		value:          'work'
		typ:            flat.source_type_id('void')
		children_count: 129
	}
	mut tc := types.TypeChecker.new(&a)
	params := [types.Type(types.int_)]
	tc.fn_param_types['work'] = params
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	first := g.compute_collect_gen_fn_prep(node, 'main', '')
	assert first.ptypes == params
	assert first.ptypes.data == params.data

	a.nodes[int(parameter)].typ = flat.source_type_id('&int')
	a.nodes[int(parameter)].is_mut = true
	a.nodes[int(parameter)].op = .amp
	pointers := [*tc.parse_type(flat.source_type_id('&int'))]
	tc.fn_param_types['work'] = pointers
	changed := g.compute_collect_gen_fn_prep(node, 'main', '')
	assert changed.ptypes.len == 1
	assert changed.ptypes[0].name() == '&&int'
	assert pointers[0].name() == '&int'
	assert changed.ptypes.data != pointers.data
}

fn test_same_named_fn_signatures_are_resolved_in_the_current_module() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	main_params := [types.Type(types.int_)]
	tc.cur_module = 'main'
	g.register_fn_decl_signature_type('make', 'make', main_params, []bool{}, false, false,
		types.Type(types.int_))
	tc.cur_module = 'builtin'
	g.register_fn_decl_signature_type('make', 'make', []types.Type{}, []bool{}, false,
		false, types.Type(types.string_))

	tc.cur_module = 'main'
	assert g.param_types_for('make', 'make') == main_params
	assert g.fn_decl_return_type_for_call_name('make') or { types.Type(types.void_) } == types.Type(types.int_)
	tc.cur_module = 'builtin'
	assert g.param_types_for('make', 'make') == []
	assert g.fn_decl_return_type_for_call_name('make') or { types.Type(types.void_) } == types.Type(types.string_)
}

fn test_local_pointer_alias_branch_assignment_merges_outer_markers() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	int_type := types.Type(types.int_)
	ptr_type := types.Type(types.Pointer{
		base_type: types.new_type_reference(int_type)
	})

	tc.push_scope()
	tc.cur_scope.insert_with_owner_id(flat.source_type_id('x'), 'x', int_type)
	arg_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('arg'), 'arg', int_type)
	g.cur_mut_params['arg'] = true
	g.cur_mut_param_owners['arg'] = arg_owner
	p_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('p'), 'p', ptr_type)
	g.declare_local_pointer_alias_source(p_owner, 'x')

	tc.push_scope()
	g.enter_conditional_branch(true)
	arg_id := stmt_test_node(mut a, .ident, 'arg', [])
	amp_arg := stmt_test_prefix(mut a, .amp, arg_id)
	g.track_local_pointer_alias_assign(flat.Node{
		kind:  .ident
		value: 'p'
	}, amp_arg)
	assert g.local_pointer_alias_source('p') or { '' } == 'x'
	assert !g.local_pointer_alias_source_is_mut_param('p')
	g.leave_conditional_branch()
	tc.pop_scope()

	maybe_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('maybe'), 'maybe', ptr_type)
	tc.push_scope()
	g.enter_conditional_branch(true)
	x_id := stmt_test_node(mut a, .ident, 'x', [])
	amp_x := stmt_test_prefix(mut a, .amp, x_id)
	g.track_local_pointer_alias_assign(flat.Node{
		kind:  .ident
		value: 'maybe'
	}, amp_x)
	assert g.local_pointer_alias_source('maybe') or { '' } == ''
	assert !g.local_pointer_alias_assignment_can_clear(maybe_owner)
	g.leave_conditional_branch()
	tc.pop_scope()

	g.declare_local_pointer_alias_source_kind(p_owner, 'arg', true)
	tc.push_scope()
	g.enter_conditional_branch(true)
	g.track_local_pointer_alias_assign(flat.Node{
		kind:  .ident
		value: 'p'
	}, amp_x)
	assert g.local_pointer_alias_source('p') or { '' } == 'arg'
	assert !g.local_pointer_alias_source_is_mut_param('p')
	g.leave_conditional_branch()
	tc.pop_scope()
	tc.pop_scope()
}

fn test_local_pointer_alias_branch_assignment_without_outer_marker_stays_conditional() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	int_type := types.Type(types.int_)
	ptr_type := types.Type(types.Pointer{
		base_type: types.new_type_reference(int_type)
	})

	tc.push_scope()
	tc.cur_scope.insert_with_owner_id(flat.source_type_id('x'), 'x', int_type)
	tc.cur_scope.insert_with_owner_id(flat.source_type_id('p'), 'p', ptr_type)
	tc.push_scope()
	g.enter_conditional_branch(true)
	x_id := stmt_test_node(mut a, .ident, 'x', [])
	amp_x := stmt_test_prefix(mut a, .amp, x_id)
	g.track_local_pointer_alias_assign(flat.Node{
		kind:  .ident
		value: 'p'
	}, amp_x)
	assert g.local_pointer_alias_source('p') or { '' } == ''
	assert !g.local_pointer_alias_source_is_mut_param('p')
	g.leave_conditional_branch()
	tc.pop_scope()
	tc.pop_scope()
}

fn test_pointer_alias_stack_source_propagates_identifier_aliases() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	int_type := types.Type(types.int_)
	ptr_type := types.Type(types.Pointer{
		base_type: types.new_type_reference(int_type)
	})

	tc.push_scope()
	tc.cur_scope.insert_with_owner_id(flat.source_type_id('x'), 'x', int_type)
	p_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('p'), 'p', ptr_type)
	x_id := stmt_test_node(mut a, .ident, 'x', [])
	amp_x := stmt_test_prefix(mut a, .amp, x_id)
	g.track_local_pointer_alias_source(flat.Node{
		kind:  .ident
		value: 'p'
	}, p_owner, amp_x, ptr_type)
	assert g.local_pointer_alias_source('p') or { '' } == 'x'
	assert !g.local_pointer_alias_source_is_mut_param('p')

	q_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('q'), 'q', ptr_type)
	p_id := stmt_test_node(mut a, .ident, 'p', [])
	g.track_local_pointer_alias_source(flat.Node{
		kind:  .ident
		value: 'q'
	}, q_owner, p_id, ptr_type)
	assert g.local_pointer_alias_source('q') or { '' } == 'x'
	assert !g.local_pointer_alias_source_is_mut_param('q')

	assigned_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('assigned'), 'assigned', ptr_type)
	g.declare_local_pointer_alias_source(assigned_owner, '')
	g.track_local_pointer_alias_assign(flat.Node{
		kind:  .ident
		value: 'assigned'
	}, p_id)
	assert g.local_pointer_alias_source('assigned') or { '' } == 'x'

	mut_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('mut_alias'), 'mut_alias', ptr_type)
	g.declare_local_pointer_alias_source_kind(mut_owner, 'x', true)
	mut_id := stmt_test_node(mut a, .ident, 'mut_alias', [])
	mut_copy_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('mut_copy'), 'mut_copy', ptr_type)
	g.track_local_pointer_alias_source(flat.Node{
		kind:  .ident
		value: 'mut_copy'
	}, mut_copy_owner, mut_id, ptr_type)
	assert g.local_pointer_alias_source('mut_copy') or { '' } == 'x'
	assert g.local_pointer_alias_source_is_mut_param('mut_copy')
	tc.pop_scope()
}

fn test_heap_local_memdup_expr_uses_aligned_memdup_for_aligned_structs() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.tc = &tc
	g.register_struct_decl_info('Aligned', 'Aligned', 'main', '', flat.Node{
		value: 'Aligned'
		typ:   flat.source_type_id('aligned=64')
	})
	aligned_type := types.Type(types.Struct{
		name_id: flat.source_type_id('Aligned')
	})
	pointer_copy := g.heap_local_memdup_expr('p', aligned_type, 'Aligned', true)
	pointer_expected := '(Aligned*)v_aligned_memdup(p, sizeof(Aligned), 64)'
	assert pointer_copy == pointer_expected
	value_copy := g.heap_local_memdup_expr('x', aligned_type, 'Aligned', false)
	value_expected := '(Aligned*)v_aligned_memdup(&x, sizeof(Aligned), 64)'
	assert value_copy == value_expected
	plain_type := types.Type(types.Struct{
		name_id: flat.source_type_id('Plain')
	})
	assert g.heap_local_memdup_expr('p', plain_type, 'Plain', true) == '(Plain*)memdup(p, sizeof(Plain))'
	tc.structs[flat.source_type_id('Holder')] = [types.StructField{
		name: 'values'
		typ:  types.Type(types.ArrayFixed{ elem_type: aligned_type, len: 2 })
	}]
	holder_type := types.Type(types.Struct{ name_id: flat.source_type_id('Holder') })
	assert g.heap_local_memdup_expr('h', holder_type, 'Holder', false) == '(Holder*)v_aligned_memdup(&h, sizeof(Holder), V_ALIGNOF(Holder))'
	assert g.pointer_free_needs_aligned_free(types.Type(types.Pointer{ base_type: holder_type }))
	assert !g.pointer_free_needs_aligned_free(types.Type(types.Pointer{ base_type: plain_type }))
}

fn test_heap_local_address_expr_copies_pointer_local_slot() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	int_ptr := types.Type(types.Pointer{
		base_type: &types.Type(types.int_)
	})
	int_ptr_ptr := types.Type(types.Pointer{
		base_type: types.new_type_reference(int_ptr)
	})
	tc.push_scope()
	tc.cur_scope.insert_with_owner_id(flat.source_type_id('p'), 'p', int_ptr)
	p_id := stmt_test_node(mut a, .ident, 'p', [])
	amp_p_id := stmt_test_prefix(mut a, .amp, p_id)
	heap_expr := g.heap_local_address_expr(amp_p_id, int_ptr_ptr) or {
		assert false, 'expected the address of a pointer local to escape through a heap copy'
		return
	}
	assert heap_expr == '(i64**)memdup(&p, sizeof(i64*))'
	tc.pop_scope()
}

fn test_heap_local_address_expr_copies_selector_from_stack_alias() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	int_type := types.Type(types.int_)
	struct_type := types.Type(types.Struct{
		name_id: flat.source_type_id('S')
	})
	struct_ptr := types.Type(types.Pointer{
		base_type: types.new_type_reference(struct_type)
	})
	int_ptr := types.Type(types.Pointer{
		base_type: types.new_type_reference(int_type)
	})
	tc.structs[flat.source_type_id('S')] = [types.StructField{
		name: 'x'
		typ:  int_type
	}]
	tc.push_scope()
	tc.cur_scope.insert_with_owner_id(flat.source_type_id('s'), 's', struct_type)
	p_owner := tc.cur_scope.insert_with_owner_id(flat.source_type_id('p'), 'p', struct_ptr)
	g.declare_local_pointer_alias_source(p_owner, 's')
	p_id := stmt_test_node(mut a, .ident, 'p', [])
	selector_id := stmt_test_node(mut a, .selector, 'x', [p_id])
	amp_selector_id := stmt_test_prefix(mut a, .amp, selector_id)
	heap_expr := g.heap_local_address_expr(amp_selector_id, int_ptr) or {
		assert false, 'expected a selected field in stack-aliased storage to escape through a heap copy'
		return
	}
	assert heap_expr == '(i64*)memdup_noscan(&p->x, sizeof(i64))'
	g.declare_local_pointer_alias_source_kind(p_owner, 'arg', true)
	mut_param_expr := g.heap_local_address_expr(amp_selector_id, int_ptr) or {
		assert false, 'expected a selected field backed by a mut parameter to keep its address'
		return
	}
	assert mut_param_expr == '&p->x'
	g.declare_local_pointer_alias_source(p_owner, '')
	external_expr := g.heap_local_address_expr(amp_selector_id, int_ptr) or {
		assert false, 'expected a selected field in non-stack storage to keep its address'
		return
	}
	assert external_expr == '&p->x'
	tc.pop_scope()
}

fn test_inline_asm_x86_reverses_every_structured_operand() {
	aliases := {
		'dst': true
		'src': true
	}
	assert lower_c_inline_asm_template('imul dst, src, 7', 'amd64', aliases, true) == 'imul \$7, %[src], %[dst]'
	assert lower_c_inline_asm_template('mov dst, src', 'amd64', aliases, true) == 'mov %[src], %[dst]'
}

fn test_inline_asm_x86_port_io_uses_32_bit_view_of_wide_operands() {
	aliases := {
		'port':  true
		'value': true
	}
	wide := {
		'value': true
	}
	assert lower_c_inline_asm_template_with_wide_aliases('in value, port', 'amd64', aliases,
		wide, true) == 'in %[port], %k[value]'
	assert lower_c_inline_asm_template_with_wide_aliases('out port, value', 'amd64', aliases,
		wide, true) == 'out %k[value], %[port]'
	assert lower_c_inline_asm_template_with_wide_aliases('mov value, port', 'amd64', aliases,
		wide, true) == 'mov %[port], %[value]'
}

fn test_inline_asm_intel_templates_keep_destination_first_order() {
	aliases := {
		'value':     true
		'increment': true
	}
	assert lower_c_inline_asm_intel_template('add value, increment', aliases, false) == 'add %V[value], %V[increment]'
	assert lower_c_inline_asm_intel_template('mov rax, 7', aliases, false) == 'mov rax, 7'
	assert lower_c_inline_asm_intel_template('mov rax, [value + rcx*4 + 8]', aliases, false) == 'mov rax, [%V[value] + rcx*4 + 8]'
	assert lower_c_inline_asm_intel_template('mov rax, `A`', aliases, false) == "mov rax, 'A'"
	assert lower_c_inline_asm_intel_template('loop_start:', aliases, false) == 'loop_start:'
	assert lower_c_inline_asm_intel_template('vpxord zmm0{k1}{z}, zmm0, zmm0', aliases, true) == 'vpxord zmm0%{k1%}%{z%}, zmm0, zmm0'
}

fn test_inline_asm_intel_extension_move_memory_source_widths() {
	aliases := {
		'dst':  true
		'base': true
	}
	assert lower_c_inline_asm_intel_template('movzbq dst, [base]', aliases, true) == 'movzx %V[dst], byte ptr [%V[base]]'
	assert lower_c_inline_asm_intel_template('movswq dst, [base]', aliases, true) == 'movsx %V[dst], word ptr [%V[base]]'
	assert lower_c_inline_asm_intel_template('movslq dst, [base + 4]', aliases, true) == 'movsxd %V[dst], dword ptr [%V[base] + 4]'
	assert lower_c_inline_asm_intel_template('1: MOVZWL dst, [base]', aliases, true) == '1: movzx %V[dst], word ptr [%V[base]]'
	assert lower_c_inline_asm_intel_template('movswq dst, word ptr [base]', aliases, true) == 'movswq %V[dst], word ptr [%V[base]]'
	assert lower_c_inline_asm_intel_template('movswq dst, bx', aliases, true) == 'movswq %V[dst], bx'
	assert lower_c_inline_asm_intel_template('movswq rax, [rbx]', aliases, false) == 'movswq rax, [rbx]'
	assert lower_c_inline_asm_intel_template('movswq rax, bx', aliases, false) == 'movswq rax, bx'
	assert lower_c_inline_asm_intel_template('movswq rax, word ptr [rbx]', aliases, false) == 'movswq rax, word ptr [rbx]'
	assert lower_c_inline_asm_intel_template('mov rax, [rbx]', aliases, false) == 'mov rax, [rbx]'
}

fn test_inline_asm_raw_templates_are_taken_verbatim() {
	source := '"addl %[increment], %[value]\\n\\t"
"nop%{%%k1%}\\n\\t" // trailing comment
'
	assert parse_c_inline_asm_raw_templates(source) == [
		'addl %[increment], %[value]\\n\\t',
		'nop%{%%k1%}\\n\\t',
	]
}

fn test_inline_asm_block_reads_raw_and_intel_modifiers() {
	raw := parse_c_inline_asm_block('asm amd64 raw {
	"nop\\n\\t"
	; [out] "=r" (result)
	; [lhs] "r" (lhs)
	; cc
}') or {
		assert false
		return
	}
	assert raw.arch == 'amd64'
	assert raw.is_raw
	assert !raw.is_intel
	assert raw.templates == ['nop\\n\\t']
	assert raw.output.map(it.constraint) == ['=r']
	assert raw.output.map(it.alias) == ['out']
	assert raw.input.map(it.alias) == ['lhs']
	assert raw.clobbered == ['cc']

	intel := parse_c_inline_asm_block('asm amd64 intel {
	add value, increment
	; +r (value)
}') or {
		assert false
		return
	}
	assert intel.arch == 'amd64'
	assert intel.is_intel
	assert !intel.is_raw
	assert intel.templates == ['add value, increment']
}

fn test_inline_asm_header_comments_do_not_enable_modifiers() {
	block := parse_c_inline_asm_block('asm amd64 /* raw intel */ {
	mov rax, rbx
}') or {
		assert false
		return
	}
	assert block.arch == 'amd64'
	assert !block.is_raw
	assert !block.is_intel
	assert block.templates == ['mov rax, rbx']
}

fn test_inline_asm_x86_registers_include_avx512_mask_registers() {
	assert is_c_inline_asm_x86_register('k0')
	assert is_c_inline_asm_x86_register('k7')
	assert !is_c_inline_asm_x86_register('k8')
	assert !is_c_inline_asm_x86_register('kernel')
	assert is_c_inline_asm_x86_register('tmm0')
	assert is_c_inline_asm_x86_register('tmm7')
	assert is_c_inline_asm_x86_register('bnd0')
	assert is_c_inline_asm_x86_register('bnd3')
	assert !is_c_inline_asm_x86_register('bnd4')
	assert is_c_inline_asm_x86_register('cs')
	assert is_c_inline_asm_x86_register('cr15')
	assert is_c_inline_asm_x86_register('dr0')
	assert is_c_inline_asm_x86_register('st')
	assert is_c_inline_asm_x86_register('r16')
	assert is_c_inline_asm_x86_register('r31d')
	assert !is_c_inline_asm_x86_register('r7')
	assert !is_c_inline_asm_x86_register('r32')
	assert is_c_inline_asm_x86_register('mm7')
	assert !is_c_inline_asm_x86_register('mm8')
	assert !is_c_inline_asm_x86_register('st8')
	assert !is_c_inline_asm_x86_register('tmm8')
	assert !is_c_inline_asm_x86_register('xmm32')
	assert !is_c_inline_asm_x86_register('r999')
	assert lower_c_inline_asm_template('mov ax, cs', 'amd64', map[string]bool{}, false) == 'mov %cs, %ax'
}

fn test_unsafe_value_block_scopes_direct_array_access() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	array_type := types.Type(types.Array{ elem_type: &types.Type(types.int_) })
	values := stmt_test_node(mut a, .ident, 'values', [])
	index := stmt_test_node(mut a, .int_literal, '1', [])
	element := stmt_test_node(mut a, .index, '', [values, index])
	tc.cur_scope.insert_id(flat.source_type_id('values'), 'values', array_type)
	tc.register_synth_type(values, array_type)
	tc.register_synth_type(element, types.Type(types.int_))
	expression := stmt_test_node(mut a, .expr_stmt, '', [element])
	block := stmt_test_node(mut a, .block, 'unsafe', [expression])
	g.gen_expr(block)
	unchecked := g.sb.str()
	assert unchecked.contains('.data'), unchecked
	assert !unchecked.contains('array_get('), unchecked
	assert g.unsafe_depth == 0
	g.sb.clear()
	g.gen_expr(element)
	checked := g.sb.str()
	assert checked.contains('array_get('), checked
}

fn test_lowered_ident_annotation_precedes_outer_checker_binding() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	tc.cur_scope.insert_id(flat.source_type_id('err'), 'err', types.Type(types.String{}))
	value := a.add_node(flat.Node{
		kind:  .ident
		value: 'err'
		typ:   flat.source_type_int
	})
	assert types.semantic_types_equal(g.usable_expr_type(value), types.Type(types.int_))
}

fn test_expression_type_references_survive_memo_generations() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.memo_usable_expr_types = true
	value := a.add_node(flat.Node{ kind: .ident, value: 'value', typ: flat.source_type_id('int') })
	g.begin_usable_expr_type_memo()
	first := g.usable_expr_type(value)
	assert voidptr(first) == voidptr(tc.parse_type(flat.source_type_id('int')))
	assert voidptr(first) == voidptr(g.usable_expr_type(value))
	g.end_usable_expr_type_memo()
	a.nodes[int(value)].typ = flat.source_type_id('string')
	g.begin_usable_expr_type_memo()
	second := g.usable_expr_type(value)
	assert second.name() == 'string'
	assert first.name() == 'int'
	assert voidptr(second) == voidptr(tc.parse_type(flat.source_type_id('string')))
	g.end_usable_expr_type_memo()
}

fn test_staging_declarations_do_not_evaluate_default_initializers() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.type_aliases.set(flat.source_type_id('Mapping'), 'map[string]int')
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	type_names := [
		'int',
		'&int',
		'[]int',
		'map[string]int',
		'[2]map[string]int',
		'fn (int) int',
		'?int',
		'!int',
		'Value',
		'Mapping',
	]
	for i, typ in type_names {
		lhs := a.add_node(flat.Node{
			kind:  .ident
			value: 'staging_${i}'
			typ:   flat.source_type_id(typ)
		})
		rhs := stmt_test_node(mut a, .call, 'unused_default', [])
		decl := stmt_test_node(mut a, .decl_assign,
			'__v_zeroed_stack_value_decl', [lhs, rhs])
		a.nodes[int(decl)].typ = flat.source_type_id(typ)
		a.nodes[int(decl)].is_mut = true
		g.gen_decl_assign(a.nodes[int(decl)])
		assert g.local_storage_is_mutable('staging_${i}')
		assert !g.current_decl_is_mut
	}
	generated := g.sb.str()
	for call in ['unused_default', 'new_map(', 'array_new(', 'memdup('] {
		assert !generated.contains(call), generated
	}
	assert generated.count(' = {0};') == type_names.len
	assert generated.contains('map staging_4[2]')
}

fn test_qualified_mut_parameter_copy_preserves_value_staging_storage() {
	for pointer_decl in [false, true] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		tc.structs[flat.source_type_id('snapshot.State')] = []types.StructField{}
		value_type := types.Type(types.Struct{ name_id: flat.source_type_id('snapshot.State') })
		pointer_type := types.Type(types.Pointer{ base_type: value_type })
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.cur_param_types['source'] = types.new_type_reference(pointer_type)
		g.cur_mut_params['source'] = true
		g.cur_mut_param_owners['source'] = tc.cur_scope.insert_with_owner_id(flat.source_type_id('source'), 'source', pointer_type)
		decl_type := if pointer_decl { '&snapshot.State' } else { 'snapshot.State' }
		lhs := a.add_node(flat.Node{
			kind:  .ident
			value: 'copied'
			typ:   flat.source_type_id(decl_type)
		})
		rhs := a.add_node(flat.Node{
			kind:  .ident
			value: 'source'
			typ:   flat.source_type_id('&snapshot.State')
		})
		tc.register_synth_type(rhs, pointer_type)
		decl := stmt_test_node(mut a, .decl_assign, '__v_stack_value_decl', [lhs, rhs])
		a.nodes[int(decl)].typ = flat.source_type_id(decl_type)
		g.gen_decl_assign(a.nodes[int(decl)])
		generated := g.sb.str()
		assert generated.contains(if pointer_decl {
			'snapshot__State* copied = source;'
		} else {
			'snapshot__State copied = *source;'
		}), generated
	}
}

fn test_tinyc_declarations_preserve_explicit_stack_alignment() {
	for decl_kind in ['', '__v_zeroed_stack_value_decl'] {
		mut a := flat.FlatAst.new()
		node := flat.Node{ kind: .struct_decl, value: 'Aligned', typ: flat.source_type_id('aligned=64') }
		decl := a.add_node(node)
		mut tc := types.TypeChecker.new(&a)
		tc.structs[flat.source_type_id('Aligned')] = []types.StructField{}
		tc.type_declaration_ids[flat.source_type_id('Aligned')] = [int(decl)]
		tc.declaration_attributes[int(decl)] = ['aligned: 64']
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.set_ccompiler('tcc')
		g.register_struct_decl_info_at(int(decl), node.value, node.value,
			'main', 'aligned.v', 'aligned.v', node)
		for name in ['alloca', 'v_alloca', '__internal_symbol_libc_alloca'] {
			local := stmt_test_node(mut a, .ident, name, [])
			value := stmt_test_node(mut a, .int_literal, '7', [])
			assignment := stmt_test_node(mut a, .decl_assign, '', [local, value])
			a.nodes[int(assignment)].typ = flat.source_type_id('int')
			g.gen_decl_assign(a.nodes[int(assignment)])
		}
		lhs := stmt_test_node(mut a, .ident, 'staging', [])
		rhs := stmt_test_node(mut a, .struct_init, 'Aligned', [])
		staging := stmt_test_node(mut a, .decl_assign, decl_kind, [lhs, rhs])
		a.nodes[int(staging)].typ = flat.source_type_id('Aligned')
		g.gen_decl_assign(a.nodes[int(staging)])
		generated := g.sb.str()
		assert generated.contains('= alloca(sizeof(Aligned)'), generated
		assert !generated.contains('__builtin_alloca'), generated
		assert generated.contains(' __internal_symbol_libc_alloca = 7;'), generated
		assert generated.contains(' v_alloca = 7;'), generated
		assert generated.contains(' __internal_symbol_source___internal_symbol_libc_alloca = 7;'), generated
		assert !generated.contains(' alloca ='), generated
		assert generated.contains('(size_t)(64)')
		assert generated.contains('Aligned* staging')
		if decl_kind == '__v_zeroed_stack_value_decl' {
			assert generated.contains('memset(staging, 0, sizeof(Aligned))')
		}
		assert !generated.contains('memdup')
		assert g.local_storage_c_type('staging') or { '' } == 'Aligned*'
	}
}

fn test_ownership_drop_expansion_keys_keep_kind_and_spelling_order() {
	late_id := flat.source_type_id('pkg.ZOwnershipKey')
	early_id := flat.source_type_id('pkg.AOwnershipKey')
	struct_key := ownership_drop_expansion_key(types.Type(types.Struct{ name_id: early_id }))
	interface_key := ownership_drop_expansion_key(types.Type(types.Interface{ name_id: early_id }))
	sum_key := ownership_drop_expansion_key(types.Type(types.SumType{ name_id: early_id }))
	assert struct_key != interface_key && struct_key != sum_key && interface_key != sum_key
	assert ownership_drop_expansion_key(types.Type(types.int_)) == 0
	mut keys := [sum_key, ownership_drop_expansion_key(types.Type(types.Struct{ name_id: late_id })),
		struct_key, interface_key]
	keys.sort_with_compare(compare_ownership_drop_expansion_keys)
	assert keys[0] == interface_key
	assert keys[1] == struct_key
	assert keys[3] == sum_key
}

fn test_exiting_if_branch_has_no_cleanup_after_transfer() {
	for kind in [flat.NodeKind.continue_stmt, .break_stmt] {
		mut a := flat.FlatAst.new()
		condition := stmt_test_node(mut a, .bool_literal, 'true', [])
		marker := stmt_test_node(mut a, .int_literal, '12345', [])
		statement := stmt_test_node(mut a, .expr_stmt, '', [marker])
		cleanup := stmt_test_node(mut a, .block, '', [statement])
		deferred := stmt_test_node(mut a, .defer_stmt, '', [cleanup])
		exit := stmt_test_node(mut a, kind, '', [])
		body := stmt_test_node(mut a, .block, '', [deferred, exit])
		branch := stmt_test_node(mut a, .if_expr, '', [condition, body, body])
		mut tc := types.TypeChecker.new(&a)
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		g.loop_defer_starts << 0
		g.gen_if(a.node(branch))
		output := g.sb.str()
		assert output.count('12345;') == 2, output
		assert g.ownership_scope_index == 2
		for part in output.split(if kind == .continue_stmt { 'continue;' } else { 'break;' })[1..] {
			assert part.trim_space().starts_with('}'), output
		}
	}
}
