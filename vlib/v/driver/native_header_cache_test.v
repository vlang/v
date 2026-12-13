module driver

import v.flat
import v.cmdexec
import v.gen.c as cgen
import v.modulecache
import v.pref
import os
import time

fn test_tcc_dependency_scan_tracks_native_helper_headers() {
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(tcc) {
		return
	}
	if cmdexec.run(tcc, ['-v']).exit_code != 0 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'tcc_native_dependencies_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	header := os.join_path(root, 'helper.h')
	source := os.join_path(root, 'helper.c')
	os.write_file(header, '#define HELPER_VALUE 42\n')!
	os.write_file(source, '#include "helper.h"\nint helper(void) { return HELPER_VALUE; }\n')!
	deps := c_object_dependencies(tcc, [], source)
	assert !deps.used_fallback
	// TinyCC on Windows names a quoted include by the directory of its includer
	// with `/` separators (`D:/dir/helper.h`), so compare real paths.
	files := deps.files.map(os.real_path(it))
	assert os.real_path(source) in files, deps.files.str()
	assert os.real_path(header) in files, deps.files.str()
}

fn test_macos_tcc_accepts_generated_c_objects_but_rejects_foreign_objects() {
	root := os.join_path(os.vtmp_dir(), 'tcc_object_provenance_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'helper.c')
	request := os.join_path(root, 'helper.o')
	resolved := [os.join_path(root, 'cache', 'helper_content_hash.o')]
	os.write_file(source, 'int helper(void) { return 42; }\n')!
	assert !v3_tcc_link_has_incompatible_objects(resolved, [request], '/tools/tcc.exe')
	assert v3_tcc_link_has_incompatible_objects(resolved, [request], 'clang')
	assert v3_tcc_link_has_incompatible_objects(resolved, [], '/tools/tcc.exe')
	os.write_file(request, 'prebuilt object')!
	assert v3_tcc_link_has_incompatible_objects(resolved, [request], '/tools/tcc.exe')
}

fn native_inputs_of(a &flat.FlatAst, user_c_flags []string) cgen.CacheNativeInputs {
	return cgen.cache_native_inputs(a, @VEXEROOT, pref.host_target(), user_c_flags, map[string]string{},
		map[string]bool{})
}

fn test_user_native_inputs_require_a_compiler_dependency_manifest() {
	mut a := flat.FlatAst.new()
	assert native_inputs_of(&a, []string{}).user_supplied == ''
	assert native_inputs_of(&a, ['-include', 'native.h']).user_supplied == 'native.h'
	for directive in ['include', 'insert', 'preinclude', 'postinclude'] {
		mut included := flat.FlatAst.new()
		included.add_val(.file, '/project/main.v')
		included.add_node(flat.Node{ kind: .directive, value: directive, typ: flat.source_type_id('"native.h"') })
		assert native_inputs_of(&included, []string{}).user_supplied == '"native.h"'
	}
	for flags in [['-I', '/project/include'], ['-I/project/include'], ['-isystem/project/include'],
		['-include=/project/forced.h'], ['/project/native.o'], ['@/project/c_flags.rsp']] {
		assert native_inputs_of(&a, flags).user_supplied != '', flags.str()
	}
	mut flagged := flat.FlatAst.new()
	flagged.add_val(.file, '/project/main.v')
	flagged.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I /project/include') })
	assert native_inputs_of(&flagged, []string{}).user_supplied == '/project/include'
	mut packaged := flat.FlatAst.new()
	packaged.add_val(.file, '/project/main.v')
	packaged.add_node(flat.Node{ kind: .directive, value: 'pkgconfig', typ: flat.source_type_id('sdl2') })
	assert native_inputs_of(&packaged, []string{}).user_supplied == '#pkgconfig sdl2'
}

fn test_shipped_and_system_native_inputs_keep_the_caches() {
	helper := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'flat', 'flat_payload_helpers.h'))
	mut a := flat.FlatAst.new()
	a.add_val(.file, '/project/main.v')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<stddef.h>') })
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"@VEXEROOT/vlib/v/flat/flat_payload_helpers.h"') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I @VEXEROOT/thirdparty/stdatomic/nix -lm -DV_NATIVE_TEST=1') })
	// A module shipped with V may leave a header to the C compiler's search path.
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'os', 'os.c.v'))
	a.add_val(.module_decl, 'os')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"not_shipped_system_header.h"') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I/opt/native/include') })
	inputs := native_inputs_of(&a, ['-g', '-O2', '-D GC_THREADS=1', '-lm'])
	assert inputs.user_supplied == ''
	assert inputs.module_inputs['main'] == [helper]
	assert 'os' !in inputs.module_inputs
}

fn test_parallel_c_generation_leaves_native_header_ownership_to_c_compiler() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "not_present/native.h"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "not_present/native.h" may contain shared state'
	assert header.contains('#include "not_present/native.h"')
	root := os.join_path(os.vtmp_dir(), 'parallel_user_header_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	user_header := os.join_path(root, 'native.h')
	os.write_file(user_header, 'static inline int native_value(void) { return 1; }\n')!
	user_prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${user_header}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	_, user_reason := v3_parallel_c_declaration_header(user_prefix, @VEXEROOT)
	assert user_reason == 'native include "${user_header}" may contain shared state'
}

fn test_parallel_c_generation_keeps_stateless_interfaces() {
	for path in ['os/fd_poll.h', 'builtin/track_heap_checks.h'] {
		helper := os.join_path(@VEXEROOT, 'vlib', path)
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == ''
		assert header.contains('#include "${helper}"')
		assert !header.contains('v_os_fd_poll_revents')
		// A Windows path can separate its parts with `\`, as `D:\v\vlib\os/fd_poll.h`.
		windows_spelling := prefix.replace(helper, helper.replace('/', '\\'))
		_, windows_reason := v3_parallel_c_declaration_header(windows_spelling, @VEXEROOT)
		assert windows_reason == ''
	}
}

fn test_parallel_c_generation_reports_first_opaque_include() {
	prefix := '#include "outside_native_directives.h"\n/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include <stdio.h>\n# include "first.h"\n#include "second.h"\nstatic int native_state;\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "first.h" may contain shared state'
	assert header.contains('# include "first.h"')
	assert header.contains('#include "second.h"')
}

fn test_parallel_c_generation_names_spaced_and_macro_includes() {
	for argument in ['"native.h"', 'NATIVE_HEADER'] {
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n  # \tinclude\t${argument}\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		_, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == 'native include ${argument} may contain shared state'
	}
}

fn test_parallel_c_generation_allows_angle_includes() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include <stdio.h>\n# include <stdint.h>\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == ''
	assert header.contains('#include <stdio.h>')
	assert header.contains('# include <stdint.h>')
}

fn test_parallel_c_generation_explains_native_static_state() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\nstatic int native_state;\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	_, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native C declarations may contain shared state'
}

fn test_parallel_c_generation_keeps_shipped_headers_opaque() {
	helper := os.join_path(@VEXEROOT, 'vlib', 'v', 'flat', 'flat_payload_helpers.h')
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n#include <stdio.h>\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "${helper}" may contain shared state'
	assert header.contains('#include "${helper}"')
	assert !header.contains('v_flat_payload_ptr_get')
	assert header.contains('#include <stdio.h>')
}

fn preprocess_native_signal_probes(root string, cases []string) ![]string {
	mut inputs := []string{cap: cases.len}
	for index, code in cases {
		path := os.join_path(root, 'signal_probe_${index}.c')
		os.write_file(path, 'signal_probe_begin_${index}\n${code}\nsignal_probe_end_${index}\n')!
		inputs << path
	}
	result := cmdexec.run('cc', ['-E', '-P', '-x', 'c', ...inputs])
	assert result.exit_code == 0, result.output
	mut outputs := []string{cap: cases.len}
	for index in 0 .. cases.len {
		begin := 'signal_probe_begin_${index}\n'
		end := '\nsignal_probe_end_${index}'
		assert result.output.contains(begin), result.output
		output := result.output.all_after(begin)
		assert output.contains(end), result.output
		outputs << output.all_before(end)
	}
	return outputs
}

fn test_parallel_c_generation_keeps_segfault_handler_state_in_owner() ! {
	$if bsd || linux {
		helper := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == 'native include "${helper}" may contain shared state'
		assert header.contains('#include "${helper}"')
		root := os.join_path(os.vtmp_dir(), 'parallel_segfault_header_${os.getpid()}_${time.now().unix_nano()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		linkage_cleanup := '\n#if defined(V_SEGFAULT_HANDLER_INSTALL_LINKAGE) || defined(V_SEGFAULT_HANDLER_SCOPE)\n#error leaked installer linkage macro\n#endif\n'
		runtime_header := '#include "${helper}"\n' + linkage_cleanup
		// Body units get a declaration, the owner keeps the handler state,
		// and the standalone translation unit retains internal linkage.
		outputs := preprocess_native_signal_probes(root, [
			'#define V_PARALLEL_CC 1\n' + header + linkage_cleanup,
			'#define V_PARALLEL_CC 1\n#define V_PARALLEL_CC_OUT_0 1\n' + runtime_header,
			runtime_header,
		])!
		non_owner := outputs[0]
		assert non_owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv);'), non_owner
		assert !non_owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), non_owner
		for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed',
			'v_segfault_signal_handler'] {
			assert !non_owner.contains(name), non_owner
		}
		owner := outputs[1]
		assert owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), owner
		assert !owner.contains('static void v_install_segfault_handler('), owner
		for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed'] {
			assert owner.contains(name), owner
		}
		monolithic := outputs[2]
		assert monolithic.contains('static void v_install_segfault_handler('), monolithic
	}
}

fn test_parallel_c_generation_splits_with_the_segfault_handler() {
	helper := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "${helper}" may contain shared state'
	assert header.contains('#include "${helper}"')
	assert !header.contains('void v_install_segfault_handler(void* fallback, void* main_argv);')
}

fn test_native_dependency_list_uses_compiler_manifest_without_reading_headers() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native_manifest_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	header := os.join_path(root, 'native.h')
	nested := os.join_path(root, 'nested.h')
	os.write_file(header, '#include "nested.h"\n')!
	os.write_file(nested, '#define VALUE 3\n')!
	os.chmod(header, 0o000)!
	os.chmod(nested, 0o000)!
	defer {
		os.chmod(header, 0o644) or {}
		os.chmod(nested, 0o644) or {}
		os.rmdir_all(root) or { panic(err) }
	}
	compiler := os.join_path(root, 'cc')
	manifest := 'v3cache: ${os.quoted_path(header)} ${os.quoted_path(nested)}'
	os.write_file(compiler, '#!/bin/sh\nfor input do dependency_source="$input"; done\nprintf "%s \'%s\'\\n" ${os.quoted_path(manifest)} "$dependency_source"\n')!
	os.chmod(compiler, 0o755)!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'main.c.v'))
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"@DIR/native.h"') })
	prefs := pref.new_preferences()
	mut expected := [header, nested].map(os.real_path(it))
	expected.sort()
	assert native_build_input_paths(&a, prefs, []string{}, compiler) == expected
	empty := flat.FlatAst.new()
	assert native_build_input_paths(&empty, prefs, ['-include', header], compiler) == expected
}

fn test_cached_signal_header_has_one_owner_with_shared_program_declarations() ! {
	$if bsd || linux {
		header := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${header}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		owner_source := v3_cached_c_unit_source(prefix, true)
		declarations := v3_cached_c_unit_source(modulecache.declaration_header(prefix), false)
		body := 'void (*cached_installer(void))(void*, void*);\nint main(void) { return cached_installer() != v_install_segfault_handler; }\n'
		tcc_declarations := tcc_cached_main_source(declarations, body)
		root := os.join_path(os.vtmp_dir(), 'cached_signal_header_${os.getpid()}_${time.now().unix_nano()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		owner_path := os.join_path(root, 'owner.c')
		cached_path := os.join_path(root, 'cached.c')
		declarations_path := os.join_path(root, 'tcc_declarations.h')
		body_path := os.join_path(root, 'body.c')
		incremental_path := os.join_path(root, 'incremental.c')
		os.write_file(owner_path, owner_source)!
		cached_source := v3_cached_c_unit_source(prefix + 'void (*cached_installer(void))(void*, void*) { return v_install_segfault_handler; }\n',
			false)
		os.write_file(cached_path, cached_source)!
		os.write_file(declarations_path, tcc_declarations)!
		os.write_file(body_path, body)!
		incremental_source := v3_incremental_main_source(declarations_path, tcc_declarations, body)
		os.write_file(incremental_path, incremental_source)!
		// A cached combined source may later be split for parallel compilation.
		// The owner prelude copied into its declaration header cannot promote a body unit.
		parallel_header, reason := v3_parallel_c_declaration_header(owner_source,
			@VEXEROOT)
		assert reason == 'native include "${header}" may contain shared state'
		parallel_header_path := os.join_path(root, 'parallel.h')
		os.write_file(parallel_header_path, parallel_header)!
		parallel_source := v3_parallel_c_unit_source(parallel_header_path, body, false, false)
		// An inherited owner flag must leave cached headers as declarations.
		inherited_owner := '#define V_PARALLEL_CC_OUT_0 1\n'
		outputs := preprocess_native_signal_probes(root, [
			inherited_owner + cached_source,
			inherited_owner + tcc_declarations,
			inherited_owner + incremental_source,
			parallel_source,
			owner_source,
		])!
		for index, label in ['cached', 'declarations', 'incremental', 'parallel'] {
			preprocessed := outputs[index]
			assert preprocessed.contains('void v_install_segfault_handler('), preprocessed
			for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed',
				'v_segfault_signal_handler'] {
				assert !preprocessed.contains(name), '${label}: ${preprocessed}'
			}
			assert !preprocessed.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), preprocessed
		}
		owner := outputs[4]
		assert owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), owner
		assert !owner.contains('static void v_install_segfault_handler('), owner
		// Cached modules and incremental/TCC-style bodies resolve the same installer
		// from the physical program-prefix owner, without a second definition.
		binary := os.join_path(root, 'linked')
		linked := cmdexec.run('cc', ['-o', binary, owner_path, cached_path, incremental_path,
			...v3_default_linker_flags(pref.host_target().os, false)])
		assert linked.exit_code == 0, linked.output
		assert cmdexec.run(binary, []string{}).exit_code == 0
	}
}

fn test_only_declaration_headers_are_replicated_into_cached_objects() {
	assert modulecache.c_source_is_replicable('#include <stdio.h>\ntypedef struct { int x; } Foo;\nint foo_get(Foo *f);\nextern int foo_count;\nstatic inline int foo_one(void) { return 1; }\n')
	// A macro such as `GC_API` supplies the `extern` of a plain declaration, and
	// the linker merges weak definitions.
	assert modulecache.c_source_is_replicable('GC_API int GC_count;\n__attribute__ ((weak)) GC_API void GC_noop(void *p) { (void)p; }\n')
	assert !modulecache.c_source_is_replicable('int foo_get(void) { return 1; }\n')
	assert !modulecache.c_source_is_replicable('int foo_count = 0;\n')
	assert !modulecache.c_source_is_replicable('static int foo_count;\n')
	assert !modulecache.c_source_is_replicable('static inline int foo_next(void) {\n\tstatic int n;\n\treturn ++n;\n}\n')
	// Each cached object would get its own copy of a file-scope static object,
	// whatever its initializer or declarator looks like.
	assert !modulecache.c_source_is_replicable('static uint64_t foo_count = UINT64_C(0);\n')
	assert !modulecache.c_source_is_replicable('static int foo_count = FOO(1);\n')
	assert !modulecache.c_source_is_replicable('static int foo_size = sizeof(int);\n')
	assert !modulecache.c_source_is_replicable('static void (*foo_callback)(void);\n')
	assert !modulecache.c_source_is_replicable('static void (*foo_callback)(void) = 0;\n')
	assert !modulecache.c_source_is_replicable('static char foo_buf[sizeof(int)];\n')
	assert !modulecache.c_source_is_replicable('static int foo_counters[FOO(1)];\n')
	assert modulecache.c_source_is_replicable('static int foo_helper(int x);\n')
	assert modulecache.c_source_is_replicable('static int foo_helper(int a[sizeof(int)]);\n')
}

fn test_incremental_program_keeps_one_owner_for_cached_and_new_literals() ! {
	root := os.join_path(os.vtmp_dir(), 'incremental_literal_owner_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	declarations := 'typedef struct { const char* str; int len; int literal; } string;\nstatic const string _v3_lit_cached = {"cached", 6, 1};\nstatic inline int cached_length(void) { return _v3_lit_cached.len; }\n'
	declarations_path := os.join_path(root, 'declarations.h')
	os.write_file(declarations_path, declarations)!
	for length in [3, 7] {
		// Inline prefix code must keep its storage before the body, while each
		// edited body owns its new literal. The cached source remains reusable.
		body := 'static const string _v3_lit_cached = {"cached", 6, 1};\nstatic const string _v3_lit_new = {"new", ${length}, 1};\nint main(void) { return cached_length() != 6 || _v3_lit_cached.len != 6 || _v3_lit_new.len != ${length}; }\n'
		combined := v3_incremental_main_source(declarations_path, declarations, body)
		assert !combined.contains('static const string _v3_lit_cached =')
		assert combined.contains('static const string _v3_lit_new =')
		assert os.read_file(declarations_path)! == declarations
		source := os.join_path(root, 'main.c')
		binary := os.join_path(root, 'main')
		os.write_file(source, combined)!
		// A Windows host has no `cc`; its C compiler is the MinGW gcc.
		compiled := cmdexec.run($if windows { 'gcc' } $else { 'cc' }, ['-std=c11', '-Werror', '-o',
			binary, source])
		assert compiled.exit_code == 0, compiled.output
		assert cmdexec.run(binary, []string{}).exit_code == 0
	}
}

fn test_heap_guard_keeps_ordinary_module_caching_without_header_inspection() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin.c.v'))
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .directive, value: 'insert', typ: flat.source_type_id('"@VEXEROOT/vlib/builtin/track_heap_checks.h"') })
	inputs := native_inputs_of(&a, []string{})
	guard := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h'))
	assert guard in inputs.module_inputs['builtin']
	assert !inputs.native_paths[guard]
	closure := v3_native_input_closure(&inputs)
	assert closure.unassignable == ''
	assert guard in closure.inputs['builtin']
}

fn test_alloc_fastpaths_header_keeps_ordinary_module_caching() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin.c.v'))
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .directive, value: 'insert', typ: flat.source_type_id('"@VEXEROOT/vlib/builtin/alloc_fastpaths.h"') })
	inputs := native_inputs_of(&a, []string{})
	header := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'alloc_fastpaths.h'))
	assert header in inputs.module_inputs['builtin']
	assert !inputs.native_paths[header]
	closure := v3_native_input_closure(&inputs)
	assert closure.unassignable == ''
	assert header in closure.inputs['builtin']
}
