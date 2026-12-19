module modulecache

import os
import time
import crypto.sha256
import v.cmdexec
import v.flat
import v.parser
import v.pref
import v.types as vtypes
import v.util.cache_refresh

fn test_delegated_compilers_share_the_primary_isolated_cache() {
	root := os.join_path(os.vtmp_dir(), 'v_primary_isolated_cache_${os.getpid()}')
	previous := os.environ()
	defer {
		for name in ['V3CACHE', 'VTMP', 'V3_TEST_ISOLATE_CACHE', 'VEXE', 'V3_PRIMARY_VEXE'] {
			if name in previous { os.setenv(name, previous[name], true) } else { os.unsetenv(name) }
		}
	}
	os.unsetenv('V3CACHE')
	os.setenv('VTMP', root, true)
	os.setenv('V3_TEST_ISOLATE_CACHE', '1', true)
	primary := os.join_path(root, 'checkout', 'v')
	vroot := os.dir(primary)
	os.setenv('VEXE', os.join_path(root, 'tools', 'v3_ownership'), true)
	os.setenv('V3_PRIMARY_VEXE', primary, true)
	manager := new_manager(vroot, 'ownership', true, '', '')
	assert os.dir(manager.dir) == cache_refresh.root_dir(vroot, primary)
	assert os.dir(manager.dir) != cache_refresh.root_dir(vroot, os.executable())
	os.unsetenv('VEXE')
	os.unsetenv('V3_PRIMARY_VEXE')
	fallback := new_manager(vroot, 'ownership', true, '', '')
	assert os.dir(fallback.dir) == cache_refresh.root_dir(vroot, os.executable())
}

fn test_ownership_dispatch_refreshes_the_primary_isolated_cache() ! {
	vroot := os.real_path(@VEXEROOT)
	// The isolated cache adds two directory hashes and temporary object names.
	// Use the system temp folder to keep those paths outside the nested test session.
	root := os.join_path(os.temp_dir(), 'v3own_${os.getpid()}')
	// Mark this temporary vlib module as test data, not a library inventory entry.
	name := 'tests_o_${os.getpid()}'
	module_root := os.join_path(vroot, 'vlib', name)
	os.mkdir_all(module_root)!
	os.mkdir_all(root)!
	views := ['vlib', 'thirdparty']
	previous := os.environ()
	variables := ['V3CACHE', 'VTMP', 'V3_TEST_ISOLATE_CACHE', 'VEXE', 'V3_PRIMARY_VEXE', 'VFLAGS',
		'CFLAGS', 'LDFLAGS', 'V3_CACHE_REFRESH', 'V3_CACHE_REFRESH_ENTRY',
		'V3_CACHE_REFRESH_PROJECT_FLAGS', 'V_SKIP_VVMRC', 'VTOOLS_CACHE_DIR']
	defer {
		for variable in variables {
			if variable in previous {
				os.setenv(variable, previous[variable], true)
			} else {
				os.unsetenv(variable)
			}
		}
		// Remove the directory links before cleaning up the fixture.
		for directory in views {
			link := os.join_path(root, directory)
			if os.is_link(link) { os.rm(link) or {} }
		}
		os.rmdir_all(module_root) or {}
		os.rmdir_all(root) or {}
	}
	// Refresh finds modules and bundled TinyCC beside the launcher. Link their
	// directories into the fixture so the private launcher can stay outside the checkout.
	mut staged := true
	for directory in views {
		os.symlink(os.join_path(vroot, directory), os.join_path(root, directory)) or {
			staged = false
			break
		}
	}
	mut primary := os.real_path(@VEXE)
	if staged {
		// Keep the on-demand ownership compiler build in non-production mode.
		primary = os.join_path(os.real_path(root), 'v' + $if windows { '.exe' } $else { '' })
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', '-d', 'skip_fastc', '-o',
			primary, os.join_path(vroot, 'cmd', 'v')], vroot, {
			'VFLAGS': ''
		})
		assert build.exit_code == 0, build.output
	}
	cache_vroot := if staged { os.real_path(root) } else { vroot }
	os.unsetenv('V3CACHE')
	os.setenv('VTMP', root, true)
	os.setenv('V3_TEST_ISOLATE_CACHE', '1', true)
	os.setenv('VEXE', primary, true)
	// Avoid queuing the fixture's compiler behind other test workers.
	os.setenv('VTOOLS_CACHE_DIR', os.join_path(root, 'tools'), true)
	// A fresh primary invocation must replace an unrelated parent's identity,
	// and its ownership helper must retain that replacement after exec.
	os.setenv('V3_PRIMARY_VEXE', os.join_path(root, 'stale-parent'), true)
	os.setenv('V_SKIP_VVMRC', '1', true)
	for variable in ['VFLAGS', 'CFLAGS', 'LDFLAGS', 'V3_CACHE_REFRESH', 'V3_CACHE_REFRESH_ENTRY',
		'V3_CACHE_REFRESH_PROJECT_FLAGS'] {
		os.unsetenv(variable)
	}
	source := os.join_path(module_root, 'sample.v')
	os.write_file(source, 'module ${name}\npub fn value() int { return 1 }\n')!
	entry := os.join_path(root, 'main.v')
	os.write_file(entry, 'import ${name}\nfn main() { println(${name}.value())\n' +
		'println(\$env("VEXE"))\nprintln(\$env("V3_PRIMARY_VEXE")) }\n')!
	sanitizer_glibc := $if linux && glibc ? {
		os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang']
	} $else {
		false
	}
	program := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
	mut builds := [][]string{}
	for mode in ['-ownership', '-autofree'] {
		for prod in [false, true] {
			// Bundled TinyCC rejects -prod, so exercise the Windows production
			// dispatch with GCC.
			cc := $if windows { if prod { 'gcc' } else { 'tcc' } } $else { 'cc' }
			mut args := ['-cc', cc, '-gc', 'none', mode]
			if sanitizer_glibc { args << '-glibc' }
			if prod {
				// Exercise production cache records without optimizing the fixture.
				args << ['-prod', '-no-prod-options', '-cflags', '-O0']
			}
			args << ['-o', program, 'run', entry]
			cold := os.exec([primary, ...args])
			assert cold.exit_code == 0, cold.output
			lines := cold.output.trim_space().split_into_lines()
			assert lines.len >= 3 && lines.last() == primary, cold.output
			helper := lines[lines.len - 2]
			assert helper != primary && helper.contains('v3_ownership') && os.is_file(helper), cold.output
			matching := cache_refresh.collect(cache_vroot, primary)!.filter(it.module == name
				&& mode in it.args && ('-prod' in it.args) == prod)
			if mode == '-autofree' || prod || $if windows { true } $else { false } {
				// Autofree builds are monolithic. Production builds bypass the module
				// cache so that the C optimizer can inline imported bodies. Windows
				// builds cache no module objects: the bundled TinyCC caches them only
				// on Linux and macOS, and MinGW gcc is outside the native cache contract.
				assert matching.len == 0
			} else {
				assert matching.len > 0, 'missing cache records from ${mode} (prod=${prod}): ${cold.output}'
			}
			assert cache_refresh.collect(cache_vroot, helper)!.len == 0
			builds << args
		}
	}
	requests := cache_refresh.collect(cache_vroot, primary)!.filter(it.module == name)
	// Only the development -ownership build caches the module.
	expected_requests := $if windows { 0 } $else { 1 }
	assert requests.len == expected_requests, requests.str()
	os.write_file(source, 'module ${name}\npub fn value() int { return 2 }\n')!
	cache_refresh.refresh(primary, requests)!
	for args in builds {
		warm := os.exec([primary, ...args[..args.len - 2], '-show-timings', entry])
		assert warm.exit_code == 0, warm.output
		assert !warm.output.contains('Caching module '), warm.output
		run := os.exec([program])
		assert run.exit_code == 0, run.output
		lines := run.output.trim_space().split_into_lines()
		assert lines.len == 3 && lines[0] == '2' && lines.last() == primary, run.output
	}
}

fn test_cached_vmod_roots_stop_at_project_boundaries() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_vmod_boundary_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	parent := os.join_path(root, 'parent')
	project := os.join_path(parent, 'project')
	source_dir := os.join_path(project, 'src')
	os.mkdir_all(source_dir)!
	parent_vmod := os.join_path(parent, 'v.mod')
	os.write_file(parent_vmod, "Module { name: 'parent' }\n")!
	source_file := os.join_path(source_dir, 'main.v')
	os.write_file(source_file, 'module main\n')!
	root_before, file_before := signature_vmod_root(source_file)
	assert root_before == os.real_path(parent)
	assert file_before == os.real_path(parent_vmod)
	assert cached_vmod_root(source_file) == os.real_path(parent)

	for marker in [pref.module_search_stop_marker, '.git', '.hg', '.svn'] {
		marker_path := os.join_path(project, marker)
		os.write_file(marker_path, '')!
		bounded_root, bounded_file := signature_vmod_root(source_file)
		assert bounded_root == os.real_path(source_dir)
		assert bounded_file == ''
		assert cached_vmod_root(source_file) == os.real_path(source_dir)
		os.rm(marker_path)!
	}
}

fn test_cached_relative_flag_paths_preserve_path_selection_expressions() {
	base_dir := os.join_path(os.vtmp_dir(), 'v_modulecache_flags')
	value := r"darwin -I$when_first_existing('/opt/local/include','/opt/homebrew/include') -L$first_existing('/opt/local/lib','/opt/homebrew/lib')"
	assert cached_resolve_flag_value(value, '', os.join_path(base_dir, 'source.v')) == value
}

fn test_cached_dependency_inputs_restore_empty_variable_value() {
	expected_head := 'format=test\n'
	stamp := expected_head + 'dependency=fixed\tvalue\n' + 'dependency=external-root-owner:c:0\t\n'
	restored := cached_dependency_inputs_from_stamp('', stamp, expected_head, {
		'fixed': 'value'
	}, ['external-root-owner:']) or { panic('expected cache dependency restore') }
	assert 'external-root-owner:c:0' in restored
	assert restored['external-root-owner:c:0'] == ''
}

// Stamps name the headers in the cache relative to it, so a copy of the cache at
// another path stays valid, while a changed header still invalidates it.
fn test_object_stamp_stays_valid_in_a_copy_of_the_cache() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_relocated_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	original := os.join_path(root, 'original')
	copy := os.join_path(root, 'copy')
	os.mkdir_all(original)!
	os.write_file(os.join_path(original, 'dep.vh'), 'pub fn f()\n')!
	signature := file_signature(os.join_path(original, 'dep.vh'))
	stamp := object_entry_stamp(original, 'salt', 'source', {
		os.join_path(original, 'dep.vh'): signature
	}, 'compile')
	assert stamp.contains('dependency=${cache_dir_dependency_prefix}dep.vh\t')
	assert !stamp.contains(original)
	expected := entry_stamp('salt', 'source')
	assert object_stamp_valid(original, stamp, expected)
	os.cp_all(original, copy, true)!
	os.rmdir_all(original)!
	assert object_stamp_valid(copy, stamp, expected)
	assert object_stamp_dependencies_match(copy, stamp, {
		os.join_path(copy, 'dep.vh'): signature
	})
	assert cgen_entry_stamp(original, 'salt', 'source', {
		os.join_path(original, 'dep.vh'): signature
	}, 'generation') == cgen_entry_stamp(copy, 'salt', 'source', {
		os.join_path(copy, 'dep.vh'): signature
	}, 'generation')
	os.write_file(os.join_path(copy, 'dep.vh'), 'pub fn f(x int)\n')!
	assert !object_stamp_valid(copy, stamp, expected)
}

fn test_object_stamp_lines_are_all_checked() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_stamp_lines_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut inputs := map[string]string{}
	for name in ['a.vh', 'b.vh', 'native.h'] {
		path := os.join_path(root, name)
		os.write_file(path, name)!
		inputs[path] = file_signature(path)
	}
	stamp := object_entry_stamp(root, 'salt', 'source', inputs, 'flags')
	expected := entry_stamp('salt', 'source')
	assert object_stamp_valid(root, stamp, expected)
	assert object_stamp_dependencies_match(root, stamp, inputs)
	assert object_stamp_dependencies_match(root, stamp, map[string]string{})
	lines := stamp.trim_right('\n').split('\n')
	dependencies := lines.filter(it.starts_with('dependency='))
	assert dependencies.len == 3
	// The last line counts without its line end, too.
	assert object_stamp_valid(root, stamp.trim_right('\n'), expected)
	assert object_stamp_dependencies_match(root, stamp.trim_right('\n'), inputs)
	for i, dependency in dependencies {
		rest := lines.filter(it != dependency)
		path := dependency.all_after('=').all_before('\t')
		signature := dependency.all_after('\t').all_before('\t')
		metadata := dependency.all_after_last('\t')
		// Without it, with it twice, and with another signature.
		assert object_stamp_valid(root, rest.join('\n') + '\n', expected)
		assert !object_stamp_dependencies_match(root, rest.join('\n') + '\n', inputs), dependency
		mut doubled := lines.clone()
		doubled.insert(lines.index(dependency), dependency)
		assert !object_stamp_dependencies_match(root, doubled.join('\n') + '\n', inputs), dependency
		mut replaced := doubled.clone()
		replaced.delete(lines.index(dependencies[(i + 1) % dependencies.len]) +
			if lines.index(dependencies[(i + 1) % dependencies.len]) > lines.index(dependency) {
				1
			} else {
				0
			})
		assert !object_stamp_dependencies_match(root, replaced.join('\n') + '\n', inputs), dependency
		other := lines.map(if it == dependency {
			'dependency=${path}\t0123\t${metadata}'
		} else {
			it
		})
		assert !object_stamp_dependencies_match(root, other.join('\n'), inputs), dependency
		// Metadata that proves nothing leaves the decision to the contents.
		unknown := lines.map(if it == dependency {
			'dependency=${path}\t${signature}\t'
		} else {
			it
		})
		assert object_stamp_valid(root, unknown.join('\n'), expected), dependency
		changed := lines.map(if it == dependency { 'dependency=${path}\t0123\tother' } else { it })
		assert !object_stamp_valid(root, changed.join('\n'), expected), dependency
		for broken in ['dependency=${path}', 'dependency=${path}\t${signature}',
			'dependency=\t${signature}\t${metadata}', 'dependency=${path}\t\t${metadata}', 'other=1'] {
			text := lines.map(if it == dependency { broken } else { it }).join('\n')
			assert !object_stamp_valid(root, text, expected), broken
			assert !object_stamp_dependencies_match(root, text, inputs), broken
		}
	}
	compile := lines.filter(it.starts_with('compile='))[0]
	for broken in [lines.filter(it != compile), [...lines, compile],
		lines.map(if it == compile { 'compile=' } else { it })] {
		assert !object_stamp_valid(root, broken.join('\n'), expected), broken.str()
	}
	assert !object_stamp_valid(root, stamp, entry_stamp('salt', 'other'))
	os.write_file(os.join_path(root, 'b.vh'), 'changed')!
	assert !object_stamp_valid(root, stamp, expected)
}

// Two programs can share an object only when the object's dependencies cover both builds.
fn test_object_variants_keep_the_inputs_of_each_program() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_stamp_inputs_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	manager := Manager{
		dir:            root
		enabled:        true
		salt:           'salt'
		pkg_probes:     &PkgConfigProbes{}
		source_paths:   &SourcePaths{}
		parsed_sources: &ParsedSources{}
	}
	source := os.join_path(root, 'lib.v')
	os.write_file(source, 'module lib\n')!
	mut inputs := map[string]string{}
	for name in ['common', 'first', 'second'] {
		path := os.join_path(root, '${name}.vh')
		os.write_file(path, 'module ${name}\n')!
		inputs[path] = file_signature(path)
	}
	common := os.join_path(root, 'common.vh')
	first := os.join_path(root, 'first.vh')
	second := os.join_path(root, 'second.vh')
	first_program := {
		common: inputs[common]
		first:  inputs[first]
	}
	second_program := {
		common: inputs[common]
		second: inputs[second]
	}
	mut objects := []string{}
	for program in [first_program, second_program] {
		entry := manager.object_publish_entry('lib', [source], 'flags', program)
		os.write_file(entry.object, 'object')!
		manager.write_stamp('lib', [source], program, 'flags')!
		objects << entry.object
	}
	assert objects[0] != objects[1]
	for i, program in [first_program, second_program] {
		entry := manager.reusable_object('lib', [source], 'flags', program) or {
			panic('no object for ${program.keys()}')
		}
		assert entry.object == objects[i]
	}
	assert manager.reusable_object('lib', [source], 'flags', inputs) == none
	// A variant with more dependencies can serve a program without an exact variant.
	combined := manager.object_publish_entry('lib', [source], 'flags', inputs)
	os.write_file(combined.object, 'combined object')!
	manager.write_stamp('lib', [source], inputs, 'flags')!
	common_only := {
		common: inputs[common]
	}
	reused := manager.reusable_object('lib', [source], 'flags', common_only) or {
		panic('no object for common dependency')
	}
	assert reused.object == combined.object
	other := manager.object_publish_entry('lib', [source], 'other flags', second_program)
	os.write_file(other.object, 'other object')!
	manager.write_stamp('lib', [source], second_program, 'other flags')!
	assert manager.reusable_object('lib', [source], 'other flags', first_program) == none
	separate := manager.reusable_object('lib', [source], 'other flags', second_program) or {
		panic('no object for the other compiler flags')
	}
	assert separate.object == other.object
	assert !os.read_file(other.object_stamp)!.contains('first.vh')
	// A changed input invalidates the variants that used it and leaves the other variant usable.
	os.write_file(first, 'module first\nfn changed() {}\n')!
	assert manager.reusable_object('lib', [source], 'flags', first_program) == none
	assert manager.reusable_object('lib', [source], 'flags', inputs) == none
	surviving := manager.reusable_object('lib', [source], 'flags', second_program) or {
		panic('the second variant should still be reusable')
	}
	assert surviving.object == objects[1]
	os.write_file(source, 'module lib\nfn changed() {}\n')!
	assert manager.reusable_object('lib', [source], 'flags', second_program) == none
}

fn test_native_declaration_api_macro_definition_is_not_localized() {
	source := '#ifdef LIB_IMPL\nLIB_API_DECL void exported(void) {\n}\n#else\nLIB_API_DECL void exported(void);\n#endif\nint helper(void) {\n\treturn 1;\n}\n'
	declarations := c_native_declaration_directives(source)
	assert declarations.contains('LIB_API_DECL void exported(void) {')
	assert !declarations.contains('static LIB_API_DECL void exported(void) {')
	assert declarations.contains('static int helper(void) {')
}

fn test_declaration_header_keeps_macro_static_inline_function() {
	source := '#ifdef _MSC_VER
#define V_TEST_STATIC_INLINE static __inline
#else
#define V_TEST_STATIC_INLINE static inline
#endif
V_TEST_STATIC_INLINE int local_helper(void) {
	return 42;
}
int external_helper(void) {
	return local_helper();
}
'
	header := declaration_header(source)
	assert header.contains('V_TEST_STATIC_INLINE int local_helper(void) {')
	assert header.contains('return 42;')
	assert header.contains('int external_helper(void);')
	assert !header.contains('return local_helper();')
}

fn test_declaration_header_keeps_macro_static_string_definitions() {
	source := '#define _SL(name, text, length) static const char *name = text;\n_SL(first, " __attribute__((", 16);\n_SL(second, ") && (*(", 8);\n_SL(third, "#define VALUE {", 15);\nint global = 42;\n'
	header := declaration_header(source)
	assert header.contains('_SL(first, " __attribute__((", 16);')
	assert header.contains('_SL(second, ") && (*(", 8);')
	assert header.contains('_SL(third, "#define VALUE {", 15);')
	assert !header.contains('extern _SL(')
	assert header.contains('extern int global;')
}

fn test_replicated_function_static_storage_detection() {
	assert c_source_replicated_function_has_static_storage('static inline int next_value(void) {
	static int state = 0;
	return ++state;
}
')
	assert c_source_replicated_function_has_static_storage('#define LOCAL_STORAGE static
static inline int next_value(void) {
	LOCAL_STORAGE int state = 0;
	return ++state;
}
')
	assert c_source_replicated_function_has_static_storage('extern "C" { static inline int next_value(void) { static int state; return ++state; } }
')
	assert c_source_replicated_function_has_static_storage('#define DEF(name) \\
	static inline int name(void) { \\
		static int state; \\
		return ++state; \\
	}
DEF(next_value)
')
	assert !c_source_replicated_function_has_static_storage('int next_value(void) {
	static int state = 0;
	return ++state;
}
')
	assert !c_source_replicated_function_has_static_storage('static inline int next_value(void) {
	// static int comment_state;
	const char *text = "static int string_state";
	return text[0];
}
')
}

fn test_cached_file_line_uses_source_file_name() {
	source := 'return [@FILE, @FILE_LINE, @LINE]'
	source_file := os.join_path(os.vtmp_dir(), 'nested', 'origin.v')
	rewritten := cached_embedded_source_paths(source, '', source_file, 5)
	// The path is a V string literal, so a Windows `\` separator is escaped.
	file_literal := os.real_path(source_file).replace('\\', '\\\\')
	assert rewritten == "return ['${file_literal}', 'origin.v:5', '5']"
}

fn test_without_duplicate_static_string_definitions_keeps_new_literals() {
	existing := '#include <Cocoa/Cocoa.h>
static string _v_lit_1_44bd55d473cd3ef7 = {".", 1, 1};
static inline int native_value(void) { return 42; }
'
	source := 'static string _v_lit_1_44bd55d473cd3ef7 = {".", 1, 1};
static string _v_lit_1_44bd54d473cd3d44 = {"/", 1, 1};
'
	cleaned := without_duplicate_static_string_definitions(source, existing)
	assert !cleaned.contains('_v_lit_1_44bd55d473cd3ef7')
	assert cleaned.contains('_v_lit_1_44bd54d473cd3d44')
}

fn test_cached_runtime_literal_rewrite_preserves_const_storage_and_sharing() {
	old_symbol := cached_c_string_symbol('cold')
	new_symbol := cached_c_string_symbol('done')
	source := 'static const string ${old_symbol} = {(u8*)"cold", 4, 1};\n${c_body_begin}\nvoid main(void) { use(${old_symbol}); use(${old_symbol}); }\n'
	rewritten := rewrite_cached_runtime_strings(source, ['cold', 'cold'], ['done', 'done']) or {
		panic('expected both occurrences of the shared literal to be rewritten')
	}
	definition := 'static const string ${new_symbol} = {(u8*)"done", 4, 1};'
	assert rewritten.count(definition) == 1
	assert !rewritten.contains('"cold"')
	assert !rewritten.contains(old_symbol)
	assert rewritten.contains('use(${new_symbol}); use(${new_symbol});')
	if _ := rewrite_cached_runtime_strings(source, ['cold', 'cold'], ['done', 'cold']) {
		assert false, 'changing one occurrence must not rewrite an unchanged shared literal'
	}
}

fn test_static_const_body_literals_are_preserved_and_deduplicated() {
	first := 'static const string _v_lit_1_44bd55d473cd3ef7 = {".", 1, 1};\n'
	second := 'static const string _v_lit_1_44bd54d473cd3d44 = {"/", 1, 1};\n'
	source := first + second + 'void main__main(void) { println(_v_lit_1_44bd54d473cd3d44); }\n'
	assert static_string_definitions(source) == first + second
	assert without_duplicate_static_string_definitions(source, first) == second + 'void main__main(void) { println(_v_lit_1_44bd54d473cd3d44); }\n'
	assert materialize_cached_body_string_definitions('// V3CACHE_BASELINE ' + first + second) == first + second
	assert !prune_unreferenced_static_string_definitions(source).contains('_v_lit_1_44bd55d473cd3ef7')
}

// split_literal_definition is how cgen writes a literal too long for one C source
// line: adjacent literals, each on a line of its own.
fn split_literal_definition(symbol string, parts []string) string {
	value := parts.join('')
	return 'static const string ${symbol} = {"' + parts.join('"\n"') + '", ${value.len}, 1};\n'
}

fn test_split_literal_definitions_are_kept_or_dropped_whole() {
	unused := split_literal_definition(cached_c_string_symbol('aaaabbbbcccc'), ['aaaa', 'bbbb',
		'cccc'])
	used_symbol := cached_c_string_symbol('ddddeeee')
	used := split_literal_definition(used_symbol, ['dddd', 'eeee'])
	short := 'static const string _v_lit_1_44bd55d473cd3ef7 = {".", 1, 1};\n'
	body := 'void f(void) { println(${used_symbol}); }\n'
	source := unused + short + used + body
	assert prune_unreferenced_static_string_definitions(source) == used + body
	assert static_string_definitions(source) == unused + short + used
	assert static_string_definition_texts(source) == [unused.trim_right('\n'), short.trim_right('\n'),
		used.trim_right('\n')]
	assert without_duplicate_static_string_definitions(source, unused + short) == used + body
}

fn test_split_literal_definitions_survive_baseline_markers() {
	symbol := cached_c_string_symbol('aaaabbbbcccc')
	definition := split_literal_definition(symbol, ['aaaa', 'bbbb', 'cccc'])
	mut markers := ''
	for line in definition.split_into_lines() {
		markers += '// V3CACHE_BASELINE ${line}\n'
	}
	body := 'void f(void) { println(${symbol}); }\n'
	assert materialize_cached_body_string_definitions(markers + body) == definition + body
	// A real definition takes precedence over the recorded one, whole.
	assert materialize_cached_body_string_definitions(markers + definition + body) == definition + body
}

fn test_cached_runtime_literal_rewrite_replaces_split_definitions() {
	old_value := 'aaaabbbbcccc'
	new_value := 'aaaabbbbdddd'
	old_symbol := cached_c_string_symbol(old_value)
	new_symbol := cached_c_string_symbol(new_value)
	source := split_literal_definition(old_symbol, ['aaaa', 'bbbb', 'cccc']) +
		'${c_body_begin}\nvoid main(void) { use(${old_symbol}); }\n'
	rewritten := rewrite_cached_runtime_strings(source, [old_value], [new_value]) or {
		panic('expected the split literal to be rewritten')
	}
	assert !rewritten.contains(old_symbol)
	assert !rewritten.contains('"cccc"')
	assert rewritten.count('static const string ${new_symbol} =') == 1
	assert rewritten.contains('use(${new_symbol});')
}

fn test_type_declarations_omit_functions_with_local_typedefs() {
	source := 'typedef struct VisibleType {
	int value;
} VisibleType;
static int local_state = 7;
static int local_static_function(void) {
	typedef struct LocalStaticType {
		int value;
	} LocalStaticType;
	LocalStaticType value = {local_state};
	return value.value;
}
inline int local_inline_function(void) {
	typedef int LocalInlineType;
	return (LocalInlineType)local_state;
}
'
	types := c_source_type_declarations(source)
	assert types.contains('VisibleType')
	assert !types.contains('local_static_function')
	assert !types.contains('LocalStaticType')
	assert !types.contains('local_inline_function')
	assert !types.contains('LocalInlineType')
	assert !types.contains('local_state')
}

fn test_type_declarations_keep_type_macro_invocations() {
	source := '#define DECLARE_TYPE(name) typedef struct { int value; } name
DECLARE_TYPE(Item);
'
	types, complete := c_source_type_declarations_with_status(source)
	assert complete
	assert types.contains('#define DECLARE_TYPE')
	assert types.contains('DECLARE_TYPE(Item);')

	object_source := '#define DECLARE_ITEM typedef int Item
DECLARE_ITEM;
'
	object_types, object_complete := c_source_type_declarations_with_status(object_source)
	assert object_complete
	assert object_types.contains('#define DECLARE_ITEM')
	assert object_types.contains('DECLARE_ITEM;')

	_, unknown_complete := c_source_type_declarations_with_status('UNKNOWN_DECL(Item);\n')
	assert !unknown_complete
	_, unknown_object_complete := c_source_type_declarations_with_status('UNKNOWN_DECL;\n')
	assert !unknown_object_complete
}

fn test_source_typedef_identifiers_ignore_comments_and_parse_declarators() {
	source := '// typedef unsigned CommentOnly;\n#define TYPE_MACRO typedef unsigned MacroOnly\n#define IGNORE(...)\nIGNORE(typedef unsigned MacroArgument);\nconst char *text = "typedef unsigned StringOnly";\ntypedef unsigned id; static inline id identity(id value) { return value; }\ntypedef void *Class;\ntypedef void (*SEL)(void);\ntypedef int Protocol(void);\nstatic inline void helper(void) { typedef unsigned LocalOnly; }\nextern "C" { typedef unsigned External; }\n'
	identifiers := c_source_typedef_identifiers(source)
	assert identifiers['id']
	assert identifiers['Class']
	assert identifiers['SEL']
	assert identifiers['Protocol']
	assert identifiers['External']
	assert !identifiers['CommentOnly']
	assert !identifiers['LocalOnly']
	assert !identifiers['MacroOnly']
	assert !identifiers['MacroArgument']
	assert !identifiers['StringOnly']
}

fn test_source_typedef_identifiers_resume_after_macro_decorated_function() {
	source := 'SOKOL_API_IMPL void draw(void) { if (1) { while (0) {} } }\ntypedef unsigned AfterBody;\n'
	identifiers := c_source_typedef_identifiers(source)
	assert identifiers['AfterBody']
}

fn test_static_variable_identifiers_ignore_asm_labels() {
	assert c_static_variable_declaration_identifiers('static int state __asm__("state_alias");') == [
		'state',
	]
	identifiers, complete :=
		c_source_static_variable_identifiers('static int state __asm__("state_alias");\n')
	assert complete
	assert identifiers['state'], identifiers.str()
	assert !identifiers['state_alias']
	function_identifiers, function_complete :=
		c_source_static_variable_identifiers('static int helper(void) __asm__("helper_alias");\n')
	assert function_complete
	assert !function_identifiers['helper']
	assert !function_identifiers['helper_alias']
}

fn test_static_storage_detects_macro_generated_declarations() {
	assert c_source_has_static_storage('#define DECL(name) static int name;\nDECL(shared_state)\n')
	assert c_source_has_static_storage('#define STORAGE static\n#define DECL(name) STORAGE int name;\nDECL(shared_state)\n')
	assert c_source_has_static_storage('#define LOCAL_FN(name) static int name(void)\nLOCAL_FN(helper) { return 1; }\n')
	assert !c_source_has_static_storage('#define DECL(name) int name;\nDECL(shared_state)\n')
}

fn test_static_variable_identifiers_classify_attributes() {
	identifiers, complete := c_source_static_variable_identifiers('__attribute__((availability(macos,introduced=14.0))) static const unsigned long DynamicStride = 42;
static inline __attribute__((__always_inline__)) __attribute__((__overloadable__)) int simd_any(int value);
')
	assert complete
	assert identifiers.keys() == ['DynamicStride']
}

fn test_static_variable_identifiers_ignore_preprocessor_directives() {
	identifiers, complete := c_source_static_variable_identifiers('/* declaration guard */
#if defined(ENABLE_STATE) \\
	&& !defined(DISABLE_STATE)
static int state;
#endif
')
	assert complete
	assert identifiers.keys() == ['state']
}

fn test_static_variable_identifiers_ignore_objc_declarations() {
	identifiers, complete := c_source_static_variable_identifiers('@interface CacheDelegate : NSObject
- (void)finish:(int)value;
@end
@protocol ForwardDeclaration;
static int state;
')
	assert complete
	assert identifiers.keys() == ['state']
}

fn test_static_variable_identifiers_track_objc_function_braces() {
	identifiers, complete := c_source_static_variable_identifiers('static void helper(void) {
	@autoreleasepool {
		static int local_state;
		if (local_state) {
			local_state++;
		}
	}
}
static int file_state;
')
	assert complete
	assert identifiers.keys() == ['file_state']
}

fn test_static_variable_identifiers_keep_anonymous_aggregate_declarator() {
	identifiers, complete := c_source_static_variable_identifiers('static struct {
	const char *str;
	int code;
} keymap[] = {
	{"Enter", 1},
};
')
	assert complete
	assert identifiers.keys() == ['keymap']
}

fn test_static_variable_identifiers_scan_extern_c_block() {
	identifiers, complete := c_source_static_variable_identifiers('extern "C" {
static int state;
}
')
	assert complete
	assert identifiers.keys() == ['state']
}

fn test_function_identifiers_keep_name_before_suffix_macro() {
	identifiers, complete :=
		c_source_function_identifiers_with_status('#define API_SUFFIX(tag)\nstatic int api(void) API_SUFFIX(tag) {\n\treturn 1;\n}\n')
	assert complete
	assert identifiers['api']
	assert !identifiers['API_SUFFIX']
}

fn test_static_function_identifiers_exclude_exported_functions() {
	identifiers, complete :=
		c_source_static_function_identifiers_with_status('static int local_helper(void) { return 1; }\nint exported_helper(void) { return local_helper(); }\n')
	assert complete
	assert identifiers['local_helper']
	assert !identifiers['exported_helper']
}

fn test_function_identifiers_keep_name_after_return_type_macro() {
	identifiers, complete :=
		c_source_function_identifiers_with_status('#define RET(T) T\nRET(int) api(void) {\n\treturn 1;\n}\n')
	assert complete
	assert identifiers['api']
	assert !identifiers['RET']
}

fn test_function_identifiers_keep_name_before_parameter_list_macro() {
	identifiers, complete :=
		c_source_function_identifiers_with_status('#define P_(x) x\nstatic int api P_((void)) {\n\treturn 1;\n}\n')
	assert complete
	assert identifiers['api']
	assert !identifiers['P_']
	single_identifiers, single_complete :=
		c_source_function_identifiers_with_status('#define P(x) (x)\nstatic int api P(void) {\n\treturn 1;\n}\n')
	assert single_complete
	assert single_identifiers['api']
	assert !single_identifiers['P']
	old_style_identifiers, old_style_complete :=
		c_source_function_identifiers_with_status('#define EXPORT\ntypedef int MyType;\nEXPORT MyType API(foo)\nint foo;\n{\n\treturn foo;\n}\n')
	assert old_style_complete
	assert old_style_identifiers['API']
	assert !old_style_identifiers['MyType']
}

fn test_function_identifiers_unwrap_parenthesized_declarator() {
	identifiers, complete :=
		c_source_function_identifiers_with_status('static int (api)(void) {\n\treturn 1;\n}\n')
	assert complete
	assert identifiers['api']
	assert !identifiers['int']
	nested_identifiers, nested_complete :=
		c_source_function_identifiers_with_status('static int ((api))(void) {\n\treturn 1;\n}\n')
	assert nested_complete
	assert nested_identifiers['api']
	assert !nested_identifiers['int']
	attributed_identifiers, attributed_complete :=
		c_source_function_identifiers_with_status('static int (__attribute__((noinline)) api)(void) {\n\treturn 1;\n}\n')
	assert attributed_complete
	assert attributed_identifiers['api']
	assert !attributed_identifiers['int']
}

fn test_function_identifiers_recognize_function_pointer_return() {
	identifiers, complete :=
		c_source_function_identifiers_with_status('static int (*api(void))(int) {\n\treturn 0;\n}\n')
	assert complete
	assert identifiers['api']
	assert !identifiers['int']
	assert c_static_declaration_head_is_function('static int (*api(void))(int)')
	assert !c_static_declaration_head_is_function('static int (*callback)(int)')
	redundant_identifiers, redundant_complete :=
		c_source_function_identifiers_with_status('static int (*((api))(void))(int) {\n\treturn 0;\n}\n')
	assert redundant_complete
	assert redundant_identifiers['api']
	assert !redundant_identifiers['int']
	assert c_static_declaration_head_is_function('static int (*((api))(void))(int)')
}

fn test_function_identifiers_preserve_old_style_parameter_declarations() {
	identifiers, complete :=
		c_source_function_identifiers_with_status('static int api(a)\nint a;\n{\n\treturn a;\n}\n')
	assert complete
	assert identifiers['api']
}

fn test_macro_identifiers_referencing_static_helpers() {
	wrappers := c_sources_macro_identifiers_referencing([
		'#define CALL_HELPER() helper()
#define CALL_OUTER() CALL_HELPER()
#define COMMENT_ONLY() /* helper() */
#define STRING_ONLY() "helper"
',
		'#define CROSS_FILE() CALL_OUTER()',
	], {
		'helper': true
	})
	assert wrappers['CALL_HELPER']
	assert wrappers['CALL_OUTER']
	assert wrappers['CROSS_FILE']
	assert !wrappers['COMMENT_ONLY']
	assert !wrappers['STRING_ONLY']
}

fn test_source_signature_cache_content_requires_stable_metadata() {
	expected_digest := 'a'.repeat(sha256.size * 2)
	details := SourceSignatureDetails{
		signature:      'content-signature'
		validation:     ['env=NAME\tvalue']
		source_digests: [expected_digest]
	}
	if _ := source_signature_cache_content('before', 'after', details) {
		assert false, 'changed metadata must prevent source signature caching'
	}
	if _ := source_signature_cache_content('', '', details) {
		assert false, 'missing metadata must prevent source signature caching'
	}

	content := source_signature_cache_content('stable', 'stable', details) or {
		assert false, 'stable metadata should allow source signature caching'
		return
	}
	assert content.contains('metadata=stable\n')
	assert content.contains('digest=${expected_digest}\n')
	assert content.contains('source=content-signature\n')
	assert content.ends_with('complete=1\n')
}

fn test_cached_source_signature_keeps_per_file_sha256_digests() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_source_digests_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	first_path := os.join_path(root, 'first.v')
	second_path := os.join_path(root, 'second.v')
	first_source := 'module sample\n\npub fn first() {}\n'
	second_source := 'module sample\n\npub fn second() {}\n'
	os.write_file(first_path, first_source)!
	os.write_file(second_path, second_source)!
	cache_dir := os.join_path(root, 'cache')
	details := cached_source_signature_details_with_build_values(cache_dir, 'digests', [
		second_path,
		first_path,
	], '', '')
	assert details.signature.len > 0
	assert details.source_digests == [sha256.hexhash(first_source), sha256.hexhash(second_source)]
	// The metadata-valid fast path must restore the same per-file digests without
	// dropping them from the cache validity result.
	cached := cached_source_signature_details_with_build_values(cache_dir, 'digests', [
		second_path,
		first_path,
	], '', '')
	assert cached.signature == details.signature
	assert cached.source_digests == details.source_digests
}

// without_file_metadata makes file_metadata_signature report nothing for
// `paths`, as it does for a file without a usable identity, and returns the
// previous setting for restore_file_metadata.
fn without_file_metadata(paths []string) (string, bool) {
	was_set := 'V3_TEST_NO_FILE_METADATA' in os.environ()
	old := os.getenv('V3_TEST_NO_FILE_METADATA')
	os.setenv('V3_TEST_NO_FILE_METADATA', paths.join(os.path_delimiter), true)
	return old, was_set
}

fn restore_file_metadata(old string, was_set bool) {
	if was_set {
		os.setenv('V3_TEST_NO_FILE_METADATA', old, true)
	} else {
		os.unsetenv('V3_TEST_NO_FILE_METADATA')
	}
}

fn test_file_change_signature_falls_back_to_the_contents() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_change_signature_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	with_metadata := os.join_path(root, 'with_metadata.txt')
	without_metadata := os.join_path(root, 'without_metadata.txt')
	absent := os.join_path(root, 'absent.txt')
	os.write_file(with_metadata, 'first')!
	os.write_file(without_metadata, 'first')!
	old, was_set := without_file_metadata([without_metadata, absent])
	defer {
		restore_file_metadata(old, was_set)
	}
	assert file_change_signature(with_metadata) == file_metadata_signature(with_metadata)
	assert file_metadata_signature(without_metadata) == ''
	first := file_change_signature(without_metadata)
	assert first.starts_with('content:')
	assert file_change_signature_matches(without_metadata, first)
	// Same size, different bytes: only the contents tell the edit apart.
	os.write_file(without_metadata, 'other')!
	assert !file_change_signature_matches(without_metadata, first)
	assert file_change_signature(absent) == 'missing'
	os.write_file(absent, 'appeared')!
	assert !file_change_signature_matches(absent, 'missing')
}

fn test_cached_source_signature_tracks_vmod_edits_without_file_metadata() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_vmod_no_metadata_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	vmod := os.join_path(root, 'v.mod')
	os.write_file(source, 'module main\n\nconst manifest = @VMOD_FILE\n')!
	os.write_file(vmod, "Module {\n\tname: 'first'\n}\n")!
	old, was_set := without_file_metadata([vmod])
	defer {
		restore_file_metadata(old, was_set)
	}
	cache_dir := os.join_path(root, 'cache')

	first := cached_source_signature(cache_dir, 'vmod-no-metadata', [source])
	assert first.len > 0
	assert cached_source_signature(cache_dir, 'vmod-no-metadata', [source]) == first

	os.write_file(vmod, "Module {\n\tname: 'other'\n}\n")!
	second := cached_source_signature(cache_dir, 'vmod-no-metadata', [source])
	assert second.len > 0
	assert second != first
}

// On FAT, exFAT and HFS+ a same-size edit within one timestamp step keeps the
// file's metadata identical. os.utime sets whole-second times, which reproduces
// that on any file system.
fn test_cached_source_signature_tracks_edits_within_a_coarse_timestamp_step() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_coarse_mtime_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	step := time.utc().unix()
	os.write_file(source, "module main\n\nconst label = 'First'\n")!
	os.utime(source, step, step)!
	cache_dir := os.join_path(root, 'cache')

	first := cached_source_signature(cache_dir, 'coarse-mtime', [source])
	assert first.len > 0
	os.write_file(source, "module main\n\nconst label = 'Other'\n")!
	os.utime(source, step, step)!
	second := cached_source_signature(cache_dir, 'coarse-mtime', [source])
	assert second.len > 0
	assert second != first
}

fn test_version_pseudo_signature_ignores_build_clock() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_version_pseudo_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'version.v')
	os.write_file(source, 'module version\n\nconst current = @VCURRENTHASH\n') or { panic(err) }

	first := source_signature_details([source], 'build-clock-1', 'version-1')
	second := source_signature_details([source], 'build-clock-2', 'version-1')
	changed := source_signature_details([source], 'build-clock-2', 'version-2')
	assert first.signature == second.signature
	assert first.signature != changed.signature
	assert first.validation.any(it.starts_with('version='))
	assert !first.validation.any(it.starts_with('build='))
}

fn test_source_uses_pseudo_in_quoted_compile_time_paths() {
	roots := ['@VMODROOT', '@VMOD_FILE', '@VROOT']
	assert source_uses_pseudo("module m\n\nconst data = \$embed_file('@VMODROOT/data.bin')", roots)
	assert source_uses_pseudo('module m\n\n#include "@VMODROOT/header.h"', roots)
	assert source_uses_pseudo('module m\n\n#flag -I "@VMODROOT/include"', roots)
	assert source_uses_pseudo('module m\n\nconst p = \$embed_file(r"@VROOT/x")', roots)
	assert source_uses_pseudo("module m\n\nconst p = \$tmpl('@VMODROOT' + '/x.html')", roots)
	// a pseudo after a string containing `//` must still be seen
	assert source_uses_pseudo("module m\n\nconst u = 'http://x' + \$embed_file('@VMODROOT/y')", roots)
	// comments stay inert
	assert !source_uses_pseudo('module m\n\n// mentions @VMODROOT only in a comment', roots)
	assert !source_uses_pseudo("module m\n\nconst s = 'plain text'", roots)
	assert !source_uses_pseudo("module m\n\nconst s = '@VMODROOT/inert'", roots)
	assert !source_uses_pseudo('module m\n\nconst s = r"@VROOT/inert"', roots)
	assert !source_uses_pseudo('module m\n\n#define MARKER "@VMODROOT/inert"', roots)
	assert !source_uses_pseudo("module m\n\n#define X /*\n@VMODROOT\n*/\nconst s = 'inert'", roots)
	// name-boundary check still applies inside literals
	assert !source_uses_pseudo("module m\n\nconst s = \$embed_file('@VROOTX/not-a-pseudo')", roots)

	build := ['@BUILD_TIMESTAMP', '@BUILD_DATE', '@BUILD_TIME', '@VHASH', '@VCURRENTHASH']
	assert !source_uses_pseudo("module m\n\npub const marker = '@BUILD_DATE'", build)
	assert source_uses_pseudo('module m\n\npub const marker = @BUILD_DATE', build)
	assert source_uses_pseudo('module m\n\npub const build_hash = @VHASH', build)
	assert source_uses_pseudo('module m\n\npub const current_hash = @VCURRENTHASH', build)
	assert source_uses_pseudo(r"module m\n\npub const stamp = 'built ${@BUILD_TIMESTAMP}'", build)
	assert !source_uses_pseudo(r"module m\n\npub const stamp = 'literal @BUILD_TIMESTAMP ${1}'", build)
	assert !source_uses_pseudo(r"module m\n\npub const stamp = 'built \${@BUILD_TIMESTAMP}'", build)
	assert !source_uses_pseudo(r"module m\n\npub const stamp = r'built ${@BUILD_TIMESTAMP}'", build)
	assert !source_uses_pseudo(r"module m\n\npub const stamp = 'built ${/* @BUILD_TIMESTAMP */ 1}'", build)
	assert !source_uses_pseudo(r"module m\n\npub const stamp = 'built ${'@BUILD_TIMESTAMP'}'", build)
	assert source_uses_pseudo(r"module m\n\npub const stamp = 'built ${if ok { @BUILD_TIMESTAMP } else { 0 }}'", build)
	assert source_uses_pseudo(r"module m\n\npub const root = 'root ${@VMODROOT}'", roots)
}

fn test_declaration_source_lines_match_as_trimmed_lines() {
	// Lines are compared without their surrounding space, as `trim_space` leaves them.
	source := 'module m\n\n  pub const answer= 42 \t\nconst width \r\n\t__global counter = 0\nconst (\n\tcount = 1\n)\n'
	assert declaration_source_named_line_start(source, .const_decl, ['answer'])? == 10
	assert declaration_source_named_line_start(source, .const_decl, ['missing', 'answer'])? == 10
	// `const width` is followed by nothing but space, which the line does not keep.
	assert declaration_source_named_line_start(source, .const_decl, ['width']) == none
	assert declaration_source_named_line_start(source, .const_decl, ['count']) == none
	assert declaration_source_named_line_start(source, .const_decl, ['answe']) == none
	assert declaration_source_named_line_start(source, .global_decl, ['counter'])? == source.index('\t__global')?
	assert declaration_source_named_line_start(source, .global_decl, ['answer']) == none
	line_end := source.index_after_('\n', 10)
	assert declaration_source_line_matches(source, 10, line_end, .const_decl)
	assert !declaration_source_line_matches(source, 10, line_end, .fn_decl)
	assert !declaration_source_line_matches(source, 0, 8, .const_decl)
	fns := '\t pub fn f() {}\nfn\nfn g() {}'
	assert declaration_source_line_matches(fns, 0, fns.index_after_('\n', 0), .fn_decl)
	// `fn` alone ends the line: the trimmed line is not `fn ` followed by a name.
	second := fns.index_after_('\n', 0) + 1
	assert !declaration_source_line_matches(fns, second, second + 2, .fn_decl)
	assert declaration_source_line_matches(fns, second + 3, fns.len, .fn_decl)
	assert !declaration_source_line_matches(fns, 2, fns.len + 1, .fn_decl)
	assert declaration_source_line_matches('\$if macos {', 0, 11, .comptime_if)
}

fn test_vmodhash_changes_cached_source_signature_without_source_edits() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_vmodhash_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, '.git', 'refs', 'heads')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'cache_vmodhash' }\n")!
	os.write_file(os.join_path(root, '.git', 'HEAD'), 'ref: refs/heads/main\n')!
	ref_file := os.join_path(root, '.git', 'refs', 'heads', 'main')
	os.write_file(ref_file, '0123456789abcdef0123456789abcdef01234567\n')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main\n\nconst project_hash = @VMODHASH\n')!
	cache_dir := os.join_path(root, 'cache')

	first := cached_source_signature(cache_dir, 'vmodhash', [source])
	assert first.len > 0
	details := source_signature_details([source], '', '')
	assert details.validation.any(it.starts_with('vmodhash='))

	os.write_file(ref_file, 'abcdef0123456789abcdef0123456789abcdef01\n')!
	second := cached_source_signature(cache_dir, 'vmodhash', [source])
	assert second.len > 0
	assert second != first
}

fn global_qualifier_test_field(mut a flat.FlatAst, name string, type_text string, value string, qualifiers []string) flat.NodeId {
	literal := a.add_node(flat.Node{
		kind:  .int_literal
		value: value
	})
	start := a.children.len
	a.children << literal
	return a.add_node(flat.Node{
		kind:           .field_decl
		value:          name
		typ:            flat.source_type_id(type_text)
		payload:        flat.node_payload(qualifiers)
		children_start: i32(start)
		children_count: flat.child_count(1)
	})
}

// A cached module's globals are written out as V source and parsed back, so a
// qualifier dropped on the way out is lost only for consumers of the cache --
// the worst way for it to differ, since an uncached build of the same source
// keeps it. This walks that round trip: global_text() serializes, and the
// parser reads the result back.
fn test_cached_global_text_round_trips_qualifiers() {
	mut a := flat.FlatAst.new()
	fields := [
		global_qualifier_test_field(mut a, 'beacon', 'u64', '7', ['volatile']),
		global_qualifier_test_field(mut a, 'plain_counter', 'u64', '0', []),
		global_qualifier_test_field(mut a, 'fixed_limit', 'u64', '8', ['const']),
	]
	start := a.children.len
	a.children << fields
	node_id := a.add_node(flat.Node{
		kind:           .global_decl
		children_start: i32(start)
		children_count: flat.child_count(fields.len)
	})
	mut tc := vtypes.TypeChecker.new(&a)
	text := global_text(&a, &tc, 'beaconmod', a.nodes[int(node_id)])

	assert text.contains('volatile beacon u64 = 7'), text
	assert text.contains('const fixed_limit u64 = 8'), text
	// The neighbours must not pick up a qualifier of their own.
	assert text.contains('\n\tplain_counter u64 = 0\n'), text
	assert !text.contains('volatile plain_counter'), text
	assert !text.contains('volatile fixed_limit'), text
	assert !text.contains('const beacon'), text

	// And the reparse half: what a warm build reads back has to carry the
	// qualifiers the original declaration did.
	path := os.join_path(os.vtmp_dir(), 'v_cached_global_round_trip_${os.getpid()}.v')
	os.write_file(path, 'module beaconmod\n\n${text}\n') or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut prefs := pref.new_preferences()
	prefs.enable_globals = true
	mut p := parser.Parser.new(prefs)
	reparsed := p.parse_file(path)
	mut seen := 0
	for node in reparsed.nodes {
		if node.kind != .global_decl {
			continue
		}
		for i in 0 .. node.children_count {
			field := reparsed.child_node(&node, i)
			qualifiers := field.generic_params()
			match field.value {
				'beacon' {
					assert 'volatile' in qualifiers, 'beacon lost volatile: ${qualifiers}'
					assert 'const' !in qualifiers, 'beacon gained const: ${qualifiers}'
					seen++
				}
				'fixed_limit' {
					assert 'const' in qualifiers, 'fixed_limit lost const: ${qualifiers}'
					assert 'volatile' !in qualifiers, 'fixed_limit gained volatile: ${qualifiers}'
					seen++
				}
				'plain_counter' {
					assert qualifiers.len == 0, 'plain_counter gained ${qualifiers}'
					seen++
				}
				else {}
			}
		}
	}
	assert seen == 3, 'the reparsed header did not describe all three globals (${seen})'
}

fn test_module_header_preserves_module_attributes() {
	mut a := flat.FlatAst.new()
	module_id := a.add_node(flat.Node{
		kind:  .module_decl
		value: 'guarded'
	})
	a.add_node(flat.Node{
		kind:    .directive
		value:   '@attributes:${int(module_id)}'
		payload: flat.node_payload(['has_globals'])
	})
	file_children := a.begin_children()
	a.add_child(module_id)
	a.add_node(flat.Node{
		kind:           .file
		value:          'guarded.v'
		children_start: file_children
		children_count: 1
	})
	tc := vtypes.TypeChecker.new(&a)
	header := module_header(&a, &tc, 'guarded', '', map[string]string{})
	assert header.starts_with('@[has_globals]\nmodule guarded\n'), header
}

// A module that imports another one is as much a matter of declarations as one
// that does not. The node of an import carries the path it was spelled with in the
// payload that holds the type parameters of a declaration, and reading that as
// "generic" marked the header of nearly every module as one that needs its
// sources, so a warm build parsed `builtin` and the rest of them again.
fn test_module_header_of_importing_module_needs_no_source_bodies() {
	root := os.join_path(os.vtmp_dir(), 'v_header_imports_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'shapes.v')
	os.write_file(source, 'module shapes

import strings
import math.bits as b

pub struct Marker {}

pub struct Square {
pub:
	side int
}

pub fn (s Square) area() int {
	return s.side * s.side
}

pub fn describe(s Square) string {
	mut out := strings.new_builder(16)
	out.write_string(b.len_32(u32(s.area())).str())
	return out.str()
}
') or {
		panic(err)
	}
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	tc := vtypes.TypeChecker.new(a)
	header := module_header(a, &tc, 'shapes', '', map[string]string{})
	assert !header.contains(source_body_marker), header
	assert header.contains('import strings'), header
	assert header.contains('pub fn describe(s Square) string\n'), header
	// A struct without fields keeps its body: `struct Marker` alone does not parse.
	assert header.contains('pub struct Marker {\n}'), header
	header_path := os.join_path(root, 'shapes.vh')
	os.write_file(header_path, header) or { panic(err) }
	mut header_parser := parser.Parser.new(pref.new_preferences())
	reparsed := header_parser.parse_file(header_path)
	assert header_parser.diagnostics.len == 0, header_parser.diagnostics.str()
	mut structs := []string{}
	for node in reparsed.nodes {
		if node.kind == .struct_decl {
			structs << node.value
		}
	}
	assert structs == ['Marker', 'Square']
}

// header_of_source returns the header of the module `name` whose only file has
// the text `source`.
fn header_of_source(root string, name string, source string, user_defines ...string) string {
	path := os.join_path(root, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.user_defines << user_defines
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	tc := vtypes.TypeChecker.new(a)
	return module_header(a, &tc, name, '', map[string]string{})
}

fn test_module_header_keeps_the_full_body_of_a_generic_function_with_lifetimes() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_lifetimes_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	header := header_of_source(root, 'borrow', "module borrow

pub fn borrow_value['a, T](value &'a T) &'a T {
	_ = 'a string containing }'
	return value
}

pub fn later[T](value T) T {
	return value
}
", 'ownership')
	assert header.contains('return value\n}\n\npub fn later[T]'), header
	path := os.join_path(root, 'borrow.vh')
	os.write_file(path, header)!
	mut prefs := pref.new_preferences()
	prefs.user_defines << 'ownership'
	mut p := parser.Parser.new(prefs)
	_ = p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_cached_struct_c_string_default_remains_a_c_string() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_c_string_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	header := header_of_source(root, 'selector', "module selector\npub struct Options {\npub:\n selector &char = c'#canvas'\n}\n")
	assert header.contains('c"#canvas"'), header
	path := os.join_path(root, 'selector.vh')
	os.write_file(path, header)!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.any(it.kind == .char_literal && it.value == 'c:#canvas')
}

fn test_cached_c_string_spelling_keeps_escapes_and_quotes() {
	assert c_string_expr_text(r'\0') == r'c"\0"'
	assert c_string_expr_text(r'\\') == r'c"\\"'
	assert c_string_expr_text("it's") == 'c"it\'s"'
	assert c_string_expr_text(r"it\'s") == 'c"it\'s"'
	assert c_string_expr_text('say "hi"') == r'c"say \"hi\""'
}

fn test_cached_struct_field_attributes_round_trip_without_warnings() ! {
	root := os.join_path(os.vtmp_dir(), 'v_cached_field_attrs_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'options.v')
	os.write_file(source, "module options

@[params]
pub struct Options {
pub:
	tool int @[deprecated: 'use compare_files or compare_text'; deprecated_after: '2026-12-31']
	env_overwrite_var ?string = 'VDIFF_CMD' @[deprecated: 'use compare_files or compare_text'; deprecated_after: '2026-12-31']
	name string @[required; json: 'display_name']
	plain bool
}
")!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	tc := vtypes.TypeChecker.new(a)
	header := module_header(a, &tc, 'options', '', map[string]string{})
	header_path := os.join_path(root, 'options.vh')
	os.write_file(header_path, header)!
	mut header_parser := parser.Parser.new(pref.new_preferences())
	reparsed := header_parser.parse_file(header_path)
	assert header_parser.diagnostics.len == 0, header_parser.diagnostics.str()
	original_fields := a.nodes.filter(it.kind == .field_decl)
	cached_fields := reparsed.nodes.filter(it.kind == .field_decl)
	assert original_fields.len == 4
	assert cached_fields.len == original_fields.len
	for i, original in original_fields {
		cached := cached_fields[i]
		assert cached.value == original.value
		assert cached.typ_text() == original.typ_text()
		assert cached.generic_params() == original.generic_params()
		assert cached.children_count == original.children_count
		if original.children_count > 0 {
			assert expr_text(reparsed, reparsed.child(&cached, 0)) == expr_text(a, a.child(&original,
				0))
		}
	}
}

fn test_cached_constant_tables_are_typed_declarations() {
	root := os.join_path(os.vtmp_dir(), 'v_cached_const_declarations_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	header := header_of_source(root, 'tables', 'module tables
pub const data = [u64(17), 29, 41]
pub const fixed = [u8(1), 2, 3]!
pub const width = 3
pub const cast_width = i64(3)
')
	assert header.contains('pub const data []u64'), header
	assert header.contains('pub const fixed [3]u8'), header
	assert header.contains('pub const width = 3'), header
	assert header.contains('pub const cast_width = i64(3)'), header
	assert !header.contains('29'), header
	path := os.join_path(root, 'tables.vh')
	os.write_file(path, header)!
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	defer { a.free_parents() }
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := vtypes.TypeChecker.new(a)
	tc.collect(a)
	assert (tc.const_types['tables.data'] or { panic('missing data') }).name() == '[]u64'
	assert (tc.const_types['tables.fixed'] or { panic('missing fixed') }) is vtypes.ArrayFixed
	assert 'tables.data' !in tc.const_exprs
	assert 'tables.fixed' !in tc.const_exprs
	assert 'tables.cast_width' in tc.const_exprs
}

// A header declares the functions of a module and leaves out their code. A
// program that reaches a `recover()` in that code cannot tell from the header,
// and the object of the module was compiled before the program did, so the header
// says that the call is there.
fn test_module_header_says_that_the_code_of_the_module_calls_recover() {
	root := os.join_path(os.vtmp_dir(), 'v_header_recover_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	direct := header_of_source(root, 'guarded', 'module guarded

pub fn checked(n int) int {
	defer {
		if msg := recover() {
			println(msg)
		}
	}
	if n > 2 {
		panic("too big")
	}
	return n
}
')
	assert header_text_calls_recover(direct), direct
	assert direct.contains('pub fn checked(n int) int\n'), direct
	assert !direct.contains('too big'), direct
	// The call can be in a function that the header does not even declare.
	indirect := header_of_source(root, 'wrapped', 'module wrapped

fn stop() bool {
	defer {
		recover() or {}
	}
	return true
}

pub fn run() bool {
	return stop()
}
')
	assert header_text_calls_recover(indirect), indirect
	// Nothing but a call counts: not the name of a field, nor a function that the
	// module declares under that name and does not call.
	plain := header_of_source(root, 'plain', 'module plain

pub struct State {
pub:
	recover bool
}

pub fn recover_later(s State) bool {
	return s.recover
}
')
	assert !header_text_calls_recover(plain), plain
	// A program that spells the marker in a string of its own is not a header that
	// has the line.
	assert !header_text_calls_recover("module quoted\n\npub const text = '${recover_call_marker}'\n")
}

// The stamp of a header answers for it in a build that does not read the header
// itself to decide how to parse the module.
fn test_cached_entry_keeps_the_recover_flag_of_its_header() {
	root := os.join_path(os.vtmp_dir(), 'v_header_recover_entry_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	manager := Manager{
		dir:        os.join_path(root, 'cache')
		enabled:    true
		salt:       'recover'
		pkg_probes: &PkgConfigProbes{}
	}
	for name, calls in {
		'guarded': true
		'plain':   false
	} {
		source := os.join_path(root, '${name}.v')
		os.write_file(source, 'module ${name}\n\npub fn value() int {\n\treturn 1\n}\n')!
		marker := if calls { '${recover_call_marker}\n\n' } else { '' }
		manager.write_header(name, [source], 'module ${name}\n\n${marker}pub fn value() int\n')!
		entry := manager.valid_header(name, [source]) or { panic('no valid header for ${name}') }
		assert header_calls_recover(entry) == calls, name
		assert !header_needs_source(entry)
	}
}

fn test_generic_receiver_names_exclude_array_and_map_receivers() {
	assert receiver_has_generic_type_args('Stack[int].push')
	assert receiver_has_generic_type_args('datatypes.Stack[int].push')
	assert receiver_has_generic_type_args('&Pair[string, int].swap')
	// `[]u8.hex` is a method of an array, not of a generic `u8`. Stripping its
	// brackets gives `u8.hex`, and every caller of that would be taken for the
	// user of a generic method, its body embedded in the header for nothing.
	assert !receiver_has_generic_type_args('[]u8.hex')
	assert !receiver_has_generic_type_args('[]string.join')
	assert !receiver_has_generic_type_args('[4]int.sum')
	assert !receiver_has_generic_type_args('map[string]int.keys')
	assert !receiver_has_generic_type_args('?[]u8.hex')
	assert !receiver_has_generic_type_args('string.free')
}

// fake_pkg_config writes a `pkg-config` that looks up `<name>.pc` in `packages`
// and logs each of its invocations to `log`. A package that requires `dep`
// exists while `dep.pc` is at version 2, the way a real pkg-config walks the
// requirements of a package before it says that the package is there.
fn fake_pkg_config(dir string, packages string, log string) {
	os.mkdir_all(dir) or { panic(err) }
	path := os.join_path(dir, 'pkg-config')
	os.write_file(path, '#!/bin/sh
echo "\$@" >> "${log}"
if [ "\$1" = "--variable" ]; then
	echo "${packages}"
	exit 0
fi
if [ "\$1" = "--exists" ] && [ -f "${packages}/\$2.pc" ]; then
	if grep -q "^Requires: dep" "${packages}/\$2.pc" && ! grep -q "^Version: 2" "${packages}/dep.pc"; then
		exit 1
	fi
	exit 0
fi
exit 1
') or {
		panic(err)
	}
	os.chmod(path, 0o700) or { panic(err) }
}

struct FakePkgConfig {
	root      string
	packages  string
	log       string
	cache_dir string
	saved     map[string]string
	unset     []string
}

// use_fake_pkg_config puts a fake pkg-config first in PATH and clears the
// variables that would redirect its search.
fn use_fake_pkg_config(name string) FakePkgConfig {
	root := os.join_path(os.vtmp_dir(), 'v_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	packages := os.join_path(root, 'packages')
	os.mkdir_all(packages) or { panic(err) }
	log := os.join_path(root, 'invocations.log')
	fake_pkg_config(os.join_path(root, 'bin'), packages, log)
	mut saved := map[string]string{}
	mut unset := []string{}
	for variable, value in os.environ() {
		if variable == 'PATH' || variable.starts_with('PKG_CONFIG') {
			saved[variable] = value
			if variable != 'PATH' {
				unset << variable
			}
		}
	}
	for variable in unset {
		os.unsetenv(variable)
	}
	os.setenv('PATH', '${os.join_path(root, 'bin')}${os.path_delimiter}${saved['PATH']}', true)
	return FakePkgConfig{
		root:      root
		packages:  packages
		log:       log
		cache_dir: os.join_path(root, 'cache')
		saved:     saved
		unset:     unset
	}
}

fn (f FakePkgConfig) restore() {
	for variable, value in f.saved {
		os.setenv(variable, value, true)
	}
	os.rmdir_all(f.root) or {}
}

fn (f FakePkgConfig) invocations() []string {
	return (os.read_file(f.log) or { '' }).split_into_lines()
}

// settled reports whether the file system can tell this state of a package file
// from the next one already; pkg-config is asked every time until it can.
fn (f FakePkgConfig) settled(name string) bool {
	return file_metadata_signature(os.join_path(f.packages, '${name}.pc')) != ''
}

fn test_pkg_config_answers_are_recorded_until_its_packages_change() {
	$if windows {
		return
	}
	fake := use_fake_pkg_config('pkgconfig_answers')
	defer {
		fake.restore()
	}
	// One process asks once, whatever it validates.
	mut probes := &PkgConfigProbes{}
	assert !pkg_config_exists('v3-absent', fake.cache_dir, probes)
	assert !pkg_config_exists('v3-absent', fake.cache_dir, probes)
	assert fake.invocations() == ['--variable pc_path pkg-config', '--exists v3-absent']
	// The next process reads what the same pkg-config answered.
	assert !pkg_config_exists('v3-absent', fake.cache_dir, &PkgConfigProbes{})
	assert fake.invocations().len == 2
	// Installing the package changes its directory, and with it the answer.
	os.write_file(os.join_path(fake.packages, 'v3-absent.pc'), 'Name: v3-absent\n') or {
		panic(err)
	}
	if !fake.settled('v3-absent') {
		return
	}
	assert pkg_config_exists('v3-absent', fake.cache_dir, &PkgConfigProbes{})
	assert fake.invocations().last() == '--exists v3-absent'
	asked := fake.invocations().len
	assert pkg_config_exists('v3-absent', fake.cache_dir, &PkgConfigProbes{})
	assert fake.invocations().len == asked
	// Without a cache directory there is nothing to read an answer from.
	assert pkg_config_exists('v3-absent', '', &PkgConfigProbes{})
	assert fake.invocations().len == asked + 1
}

// A package is there while what it requires is there too, in a version that it
// accepts. Editing the file of a requirement in place changes neither the file
// of the package nor the listing of its directory, and still changes the answer.
fn test_pkg_config_answer_follows_an_edited_requirement() {
	$if windows {
		return
	}
	fake := use_fake_pkg_config('pkgconfig_requirement')
	defer {
		fake.restore()
	}
	os.write_file(os.join_path(fake.packages, 'foo.pc'), 'Name: foo\nRequires: dep >= 2\n') or {
		panic(err)
	}
	dep := os.join_path(fake.packages, 'dep.pc')
	os.write_file(dep, 'Name: dep\nVersion: 2\n') or { panic(err) }
	if !fake.settled('foo') || !fake.settled('dep') {
		return
	}
	assert pkg_config_exists('foo', fake.cache_dir, &PkgConfigProbes{})
	asked := fake.invocations().len
	assert pkg_config_exists('foo', fake.cache_dir, &PkgConfigProbes{})
	assert fake.invocations().len == asked
	foo_before := file_metadata_signature(os.join_path(fake.packages, 'foo.pc'))
	// The edited file is a new one, as an installer leaves it: bytes of the same
	// length that are written into a file within one step of the file system's
	// clock leave its metadata as it was.
	edited := dep + '.edited'
	os.write_file(edited, 'Name: dep\nVersion: 1\n') or { panic(err) }
	os.mv(edited, dep) or { panic(err) }
	if !fake.settled('dep') {
		return
	}
	assert file_metadata_signature(os.join_path(fake.packages, 'foo.pc')) == foo_before
	assert !pkg_config_exists('foo', fake.cache_dir, &PkgConfigProbes{})
	assert fake.invocations().last() == '--exists foo'
	assert fake.invocations().len == asked + 1
	// The answer for the edited requirement is recorded in its turn.
	assert !pkg_config_exists('foo', fake.cache_dir, &PkgConfigProbes{})
	assert fake.invocations().len == asked + 1
}

// Search permission lets pkg-config read a known package file even when the
// directory cannot be listed. A readable directory elsewhere in the search
// must not allow answers to persist without the unlisted packages' identities.
fn test_pkg_config_answers_do_not_persist_for_an_unlistable_search_directory() {
	$if windows {
		return
	}
	fake := use_fake_pkg_config('pkgconfig_unlistable')
	defer {
		os.chmod(fake.packages, 0o700) or { panic(err) }
		os.unsetenv('PKG_CONFIG_PATH')
		fake.restore()
	}
	readable := os.join_path(fake.root, 'readable')
	os.mkdir_all(readable) or { panic(err) }
	os.setenv('PKG_CONFIG_PATH', readable, true)
	executable := os.join_path(fake.root, 'bin', 'pkg-config')
	// Settle coarse file timestamps so ordinary runs reach the directory boundary.
	old_time := time.utc().unix() - coarse_mtime_recent_seconds - 1
	os.utime(executable, old_time, old_time) or { panic(err) }
	if file_metadata_signature(executable) == '' {
		// This compiler would already avoid persistent answers without a settled
		// executable identity, so the directory boundary needs no further guard.
		return
	}
	foo := os.join_path(fake.packages, 'foo.pc')
	dep := os.join_path(fake.packages, 'dep.pc')
	os.write_file(foo, 'Name: foo\nRequires: dep >= 2\n') or { panic(err) }
	os.write_file(dep, 'Name: dep\nVersion: 2\n') or { panic(err) }
	os.chmod(fake.packages, 0o111) or { panic(err) }
	if _ := os.ls(fake.packages) {
		// A privileged user may still list the directory, so this permission
		// boundary cannot be exercised by that runner.
		return
	}
	assert (os.read_file(foo) or { '' }) == 'Name: foo\nRequires: dep >= 2\n'
	assert pkg_config_exists('foo', fake.cache_dir, &PkgConfigProbes{})
	os.write_file(dep, 'Name: dep\nVersion: 1\n') or { panic(err) }
	assert !pkg_config_exists('foo', fake.cache_dir, &PkgConfigProbes{})
	assert fake.invocations().filter(it == '--exists foo').len == 2
	assert pkg_config_state_key(fake.cache_dir) == 0
}

fn program_executable_fixture(name string) (string, Manager, string, string) {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}\n') or { panic(err) }
	object := os.join_path(root, 'module.o')
	os.write_file(object, 'object') or { panic(err) }
	manager := Manager{
		dir:          os.join_path(root, 'cache')
		enabled:      true
		salt:         'salt'
		pkg_probes:   &PkgConfigProbes{}
		source_paths: &SourcePaths{}
	}
	return root, manager, source, object
}

fn test_program_executable_is_restored_for_the_inputs_that_linked_it() {
	root, manager, source, object := program_executable_fixture('program_executable')
	defer {
		os.rmdir_all(root) or {}
	}
	linked := os.join_path(root, 'linked')
	os.write_file(linked, 'first executable')!
	dependencies := {
		'module:a': 'one'
	}
	missing := os.join_path(root, 'libabsent.a')
	assert manager.valid_program_executable([source], 'flags', dependencies, 'link') == none
	object_identity := file_metadata_signature(object)
	if object_identity == '' {
		// This file system cannot tell a later edit apart: nothing is kept for it.
		return
	}
	manager.write_program_executable([source], 'flags', dependencies, 'link', [object], [
		object_identity,
	], [missing], linked, 'notices\nof the build\n')!
	cached := manager.valid_program_executable([source], 'flags', dependencies, 'link') or {
		assert false, 'the executable of the same inputs is not found'
		return
	}
	assert cached.notices == 'notices\nof the build\n'
	// Windows tells executables apart by their extension.
	exe_ext := $if windows { '.exe' } $else { '' }
	restored := os.join_path(root, 'restored${exe_ext}')
	assert cached.restore(restored)
	assert os.read_file(restored)! == 'first executable'
	assert os.is_executable(restored)
	// The restored file has the permissions of one that a linker creates: all
	// that the umask of the caller leaves.
	reference := os.join_path(root, 'reference${exe_ext}')
	mut created := os.open_file(reference, 'w', 0o777)!
	created.close()
	assert os.stat(restored)!.mode & 0o777 == os.stat(reference)!.mode & 0o777
	// The copy does not share its file with the executable that was linked.
	os.write_file(linked, 'changed after the build')!
	assert cached.restore(restored)
	assert os.read_file(restored)! == 'first executable'

	// Each input of the build is part of what the executable is found by.
	assert manager.valid_program_executable([source], 'other flags', dependencies, 'link') == none
	assert manager.valid_program_executable([source], 'flags', dependencies, 'other link') == none
	assert manager.valid_program_executable([source], 'flags', {
		'module:a': 'two'
	}, 'link') == none
	other := Manager{
		...manager
		salt: 'other salt'
	}
	assert other.valid_program_executable([source], 'flags', dependencies, 'link') == none
	assert manager.valid_program_executable([source], 'flags', dependencies, 'link') != none

	// A library that appears where the link looked for one changes the link.
	os.write_file(missing, 'library')!
	assert manager.valid_program_executable([source], 'flags', dependencies, 'link') == none
	os.rm(missing)!
	assert manager.valid_program_executable([source], 'flags', dependencies, 'link') != none

	// So does a link input that is another file than it was.
	os.rm(object)!
	os.write_file(object, 'another object')!
	assert manager.valid_program_executable([source], 'flags', dependencies, 'link') == none
}

fn test_program_executable_follows_the_program_and_keeps_one_copy() {
	root, manager, source, object := program_executable_fixture('program_executable_slot')
	defer {
		os.rmdir_all(root) or {}
	}
	linked := os.join_path(root, 'linked')
	os.write_file(linked, 'first executable')!
	no_dependencies := map[string]string{}
	// A copy that no stamp commits, as an interrupted build leaves it.
	os.mkdir_all(manager.dir)!
	abandoned := manager.program_executable_slot([source]) + '_0123456789abcdef.exe'
	os.write_file(abandoned, 'abandoned executable')!
	manager.write_program_executable([source], 'flags', no_dependencies, 'link', [object], [
		file_metadata_signature(object),
	], []string{}, linked, '')!
	assert manager.valid_program_executable([source], 'flags', no_dependencies, 'link') != none
	assert !os.exists(abandoned)
	assert os.walk_ext(manager.dir, '.exe').len == 1

	// The same program text, saved again, is the same program.
	os.write_file(source, 'fn main() {}\n')!
	assert manager.valid_program_executable([source], 'flags', no_dependencies, 'link') != none

	os.write_file(source, 'fn main() { println(1) }\n')!
	assert manager.valid_program_executable([source], 'flags', no_dependencies, 'link') == none
	os.write_file(linked, 'second executable')!
	manager.write_program_executable([source], 'flags', no_dependencies, 'link', [object], [
		file_metadata_signature(object),
	], []string{}, linked, '')!
	second := manager.valid_program_executable([source], 'flags', no_dependencies, 'link') or {
		assert false, 'the executable of the changed program is not found'
		return
	}
	restored := os.join_path(root, 'restored')
	assert second.restore(restored)
	assert os.read_file(restored)! == 'second executable'
	assert os.walk_ext(manager.dir, '.exe').len == 1

	// A copy that is not the file that was recorded is not used. Another build
	// puts a new file in its place, as here: bytes of the same length that are
	// written into the file within one step of the file system's clock would
	// leave its metadata as it was.
	replacement := second.path + '.replacement'
	os.write_file(replacement, 'second executable')!
	os.mv(replacement, second.path)!
	assert !second.restore(restored)
	assert manager.valid_program_executable([source], 'flags', no_dependencies, 'link') == none
}

fn test_program_executable_is_not_kept_for_an_input_without_an_identity() {
	root, manager, source, object := program_executable_fixture('program_executable_identity')
	defer {
		os.rmdir_all(root) or {}
	}
	linked := os.join_path(root, 'linked')
	os.write_file(linked, 'executable')!
	no_dependencies := map[string]string{}
	gone := os.join_path(root, 'gone.o')
	manager.write_program_executable([source], 'flags', no_dependencies, 'link', [gone], [
		'',
	], []string{}, linked, '') or {
		assert err.msg().contains('cannot be told apart')
		assert manager.valid_program_executable([source], 'flags', no_dependencies, 'link') == none
		_ = object
		return
	}
	assert false, 'a link input that is not there has no identity'
}

fn test_program_executable_is_not_kept_when_a_link_input_changed_during_the_link() {
	root, manager, source, object := program_executable_fixture('program_executable_race')
	defer {
		os.rmdir_all(root) or {}
	}
	linked := os.join_path(root, 'linked')
	os.write_file(linked, 'executable of the first object')!
	no_dependencies := map[string]string{}
	before := file_metadata_signature(object)
	if before == '' {
		return
	}
	absent := os.join_path(root, 'libabsent.a')
	// The object is replaced after the linker read it, before the build records it.
	replacement := os.join_path(root, 'replacement.o')
	os.write_file(replacement, 'another object')!
	os.mv(replacement, object)!
	mut refused := false
	manager.write_program_executable([source], 'flags', no_dependencies, 'link', [object], [
		before,
	], [absent], linked, '') or {
		assert err.msg().contains('changed while the program was linked'), err.msg()
		refused = true
	}
	assert refused
	assert manager.valid_program_executable([source], 'flags', no_dependencies, 'link') == none
	// So is a library that appeared where the linker had found none.
	os.write_file(absent, 'library')!
	refused = false
	manager.write_program_executable([source], 'flags', no_dependencies, 'link', [object], [
		file_metadata_signature(object),
	], [absent], linked, '') or {
		assert err.msg().contains('appeared while the program was linked'), err.msg()
		refused = true
	}
	assert refused
	// With the identities of the files that were read, the executable is kept.
	os.rm(absent)!
	manager.write_program_executable([source], 'flags', no_dependencies, 'link', [object], [
		file_metadata_signature(object),
	], [absent], linked, '')!
	assert manager.valid_program_executable([source], 'flags', no_dependencies, 'link') != none
}

fn test_real_source_paths_are_resolved_once_until_they_are_frozen() {
	root, manager, source, _ := program_executable_fixture('real_source_paths')
	defer {
		os.rmdir_all(root) or {}
	}
	link := os.join_path(root, 'link.v')
	os.symlink(source, link)!
	assert manager.real_source_path(link) == os.real_path(source)
	assert manager.real_source_paths([source, link]) == [os.real_path(source), os.real_path(source)]
	// The answer of the build stays what it was while the build runs.
	other := os.join_path(root, 'other.v')
	os.write_file(other, 'fn other() {}\n')!
	os.rm(link)!
	os.symlink(other, link)!
	assert manager.real_source_path(link) == os.real_path(source)
	manager.remember_source_path('given.v', '/resolved/given.v')
	assert manager.real_source_path('given.v') == '/resolved/given.v'
	manager.freeze_source_paths()
	// A frozen table still answers, and takes nothing new.
	assert manager.real_source_path(link) == os.real_path(source)
	late := os.join_path(root, 'late.v')
	os.symlink(source, late)!
	assert manager.real_source_path(late) == os.real_path(source)
	os.rm(late)!
	os.symlink(other, late)!
	assert manager.real_source_path(late) == os.real_path(other)
	manager.remember_source_path('late_given.v', '/resolved/late_given.v')
	assert manager.real_source_path('late_given.v') == os.real_path('late_given.v')
}

fn pkg_condition_lines(details SourceSignatureDetails) []string {
	return details.validation.filter(it.starts_with('pkg=') || it == pkg_conditions_evaluated_line)
}

// A source depends on the answer of a `$pkgconfig` condition only when a build
// evaluates the condition. Once a build that parsed the sources recorded which
// ones it evaluated, later builds neither ask about the others nor change their
// signature over them, also after the files are touched without being changed.
fn test_source_signature_depends_on_the_evaluated_pkgconfig_conditions() {
	$if windows {
		return
	}
	fake := use_fake_pkg_config('pkgconfig_conditions')
	defer {
		fake.restore()
	}
	asked := 'v3-asked-${os.getpid()}'
	untaken := 'v3-untaken-${os.getpid()}'
	path := os.join_path(fake.root, 'conditions.v')
	source := "module conditions\n\n\$if \$pkgconfig('${asked}') {\n} \$else \$if \$pkgconfig('${untaken}') {\n}\n"
	os.write_file(path, source)!
	if source_files_metadata_signature([path]) == '' {
		return
	}
	cache_dir := fake.cache_dir
	// Before any build parsed the file, the text decides.
	textual := cached_source_signature_details_resolved(cache_dir, 'conditions', [path], '', '',
		&PkgConfigProbes{}, unsafe { nil })
	assert pkg_condition_lines(textual) == ['pkg=${asked}\t0', 'pkg=${untaken}\t0']
	// A build that parsed it evaluated only the first condition.
	pref.note_pkgconfig_condition(asked)
	parsed := &ParsedSources{
		paths: {
			path: true
		}
	}
	narrowed := cached_source_signature_details_resolved(cache_dir, 'conditions', [path], '', '',
		&PkgConfigProbes{}, parsed)
	assert pkg_condition_lines(narrowed) == [pkg_conditions_evaluated_line, 'pkg=${asked}\t0']
	assert narrowed.signature != textual.signature
	assert narrowed.source_digests == textual.source_digests
	// A later build reads that record without asking about the other package.
	asked_before := fake.invocations().len
	later := cached_source_signature_details_resolved(cache_dir, 'conditions', [path], '', '',
		&PkgConfigProbes{}, unsafe { nil })
	assert later.signature == narrowed.signature
	assert '--exists ${untaken}' !in fake.invocations()[asked_before..]
	// Touched but unchanged, the file still depends on the same answers.
	os.write_file(path, source)!
	os.utime(path, int(time.now().unix() - 100), int(time.now().unix() - 100))!
	if source_files_metadata_signature([path]) == '' {
		return
	}
	touched := cached_source_signature_details_resolved(cache_dir, 'conditions', [path], '', '',
		&PkgConfigProbes{}, unsafe { nil })
	assert touched.signature == narrowed.signature
	assert '--exists ${untaken}' !in fake.invocations()[asked_before..]
	// An edit makes the text decide again, until a build parses the file.
	os.write_file(path, source + '// edited\n')!
	os.utime(path, int(time.now().unix() - 200), int(time.now().unix() - 200))!
	if source_files_metadata_signature([path]) == '' {
		return
	}
	edited := cached_source_signature_details_resolved(cache_dir, 'conditions', [path], '', '',
		&PkgConfigProbes{}, unsafe { nil })
	assert pkg_condition_lines(edited) == ['pkg=${asked}\t0', 'pkg=${untaken}\t0']
}

// Which conditions a build evaluates also depends on the environment. A record
// whose environment no longer holds does not narrow the answers of touched files.
fn test_touched_sources_with_a_changed_environment_depend_on_every_pkgconfig_condition() {
	$if windows {
		return
	}
	fake := use_fake_pkg_config('pkgconfig_condition_env')
	variable := 'V3_PKGCONFIG_CONDITION_ENV_${os.getpid()}'
	defer {
		os.unsetenv(variable)
		fake.restore()
	}
	os.setenv(variable, 'first', true)
	untaken := 'v3-env-untaken-${os.getpid()}'
	path := os.join_path(fake.root, 'environment.v')
	source := "module conditions\n\nconst value = \$env('${variable}')\n\n\$if \$pkgconfig('${untaken}') {\n}\n"
	os.write_file(path, source)!
	if source_files_metadata_signature([path]) == '' {
		return
	}
	parsed := &ParsedSources{
		paths: {
			path: true
		}
	}
	narrowed := cached_source_signature_details_resolved(fake.cache_dir, 'environment',
		[path], '', '', &PkgConfigProbes{}, parsed)
	assert pkg_condition_lines(narrowed) == [pkg_conditions_evaluated_line]
	os.setenv(variable, 'second', true)
	os.write_file(path, source)!
	os.utime(path, int(time.now().unix() - 100), int(time.now().unix() - 100))!
	if source_files_metadata_signature([path]) == '' {
		return
	}
	touched := cached_source_signature_details_resolved(fake.cache_dir, 'environment',
		[path], '', '', &PkgConfigProbes{}, unsafe { nil })
	assert pkg_condition_lines(touched) == ['pkg=${untaken}\t0']
}

// The record of a source signature tells which module each file declares, as
// long as the files are as they were when it was written.
fn test_source_signature_record_tells_the_declared_modules() {
	root := os.join_path(os.vtmp_dir(), 'v_modulecache_declared_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	first := os.join_path(root, 'first.v')
	second := os.join_path(root, 'second.v')
	os.write_file(first, '// a comment\nmodule sample\n\npub fn first() {}\n')!
	os.write_file(second, 'fn main() {}\n')!
	os.utime(first, int(time.now().unix() - 100), int(time.now().unix() - 100))!
	os.utime(second, int(time.now().unix() - 100), int(time.now().unix() - 100))!
	if source_files_metadata_signature([first, second]) == '' {
		return
	}
	m := Manager{
		dir:          os.join_path(root, 'cache')
		enabled:      true
		salt:         'declared'
		pkg_probes:   &PkgConfigProbes{}
		source_paths: &SourcePaths{}
	}
	assert m.recorded_declared_modules([first, second]) == none
	details := m.source_signature_details([second, first])
	assert details.declared_modules.len == 2
	recorded := m.recorded_declared_modules([second, first]) or { panic('no record') }
	assert recorded == {
		os.real_path(first):  'sample'
		os.real_path(second): ''
	}
	os.write_file(second, 'module other\n')!
	os.utime(second, int(time.now().unix() - 50), int(time.now().unix() - 50))!
	assert m.recorded_declared_modules([first, second]) == none
}

fn test_cached_directive_text_keeps_include_ordering_directives() {
	source_file := os.join_path(os.vtmp_dir(), 'nested', 'origin.v')
	for directive in ['preinclude', 'postinclude'] {
		system := flat.Node{
			kind:  .directive
			value: directive
			typ:   flat.source_type_id('<X11/Xlib.h>')
		}
		assert cached_directive_text(system, '/v', source_file) == '#${directive} <X11/Xlib.h>'
		expanded := flat.Node{
			kind:  .directive
			value: directive
			typ:   flat.source_type_id('"@VEXEROOT/vlib/macos/objc_bridge.h"')
		}
		assert cached_directive_text(expanded, '/v', source_file) == '#${directive} "/v/vlib/macos/objc_bridge.h"'
	}
}

fn test_source_fact_names_keep_spaces_and_separators() {
	names := ['REVIEW VALUE', 'A|B', 'PLAIN']
	assert decode_source_fact_names(encode_source_fact_names(names))? == names
	assert decode_source_fact_names('')? == []string{}
	if _ := decode_source_fact_names('zz') {
		assert false, 'a field that is not hexadecimal was read'
	}
}

fn test_write_atomic_with_long_stamp_name() ! {
	root := os.join_path(os.vtmp_dir(), 'v_stamp_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	// The final file fits the ordinary Windows path limit, but repeating the
	// basename and appending a per-writer suffix needlessly exceeds it.
	name := 's'.repeat(240 - root.len - 1 - '.stamp'.len) + '.stamp'
	path := os.join_path(root, name)
	assert path.len == 240
	write_atomic(path, 'first')!
	assert os.read_file(path)! == 'first'
	write_atomic(path, 'second')!
	assert os.read_file(path)! == 'second'
	assert os.ls(root)! == [name]
}

// An importer parses the interface of a module, not its body: a private
// non-inline body edit keeps the header valid for it, while the owner's entry,
// whose stamp covers the sources, is invalid.
fn test_interface_identity_survives_a_private_body_edit() {
	root := os.join_path(os.vtmp_dir(), 'v_import_header_private_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	manager := Manager{
		dir:            os.join_path(root, 'cache')
		enabled:        true
		salt:           'import header'
		pkg_probes:     &PkgConfigProbes{}
		source_paths:   &SourcePaths{}
		parsed_sources: &ParsedSources{}
	}
	dep_source := os.join_path(root, 'dep.v')
	dep_text := 'module dep

pub fn value() int {
	return helper()
}

fn helper() int {
	return 41
}
'
	os.write_file(dep_source, dep_text)!
	dep_header := header_of_source(root, 'dep', dep_text)
	manager.write_header('dep', [dep_source], dep_header)!
	manager.write_stamp('dep', [dep_source], map[string]string{}, 'flags')!
	dep_header_path := manager.entry('dep', [dep_source]).header
	user_source := os.join_path(root, 'user.v')
	user_text := 'module user

import dep

pub fn doubled() int {
	return dep.value() * 2
}
'
	os.write_file(user_source, user_text)!
	manager.write_header('user', [user_source], header_of_source(root, 'user', user_text))!
	manager.write_stamp('user', [user_source], {
		dep_header_path: file_signature(dep_header_path)
	}, 'flags')!

	// A private body edit changes the sources, not the declarations.
	edited := dep_text.replace('return 41', 'return 43')
	os.write_file(dep_source, edited)!
	assert header_of_source(root, 'dep', edited) == dep_header

	mut dependency_metadata := map[string]string{}
	assert manager.valid_entry_with_metadata_cache('dep', [dep_source], mut
		dependency_metadata) == none
	assert manager.valid_header('dep', [dep_source]) == none
	imported := manager.valid_import_header('dep', [dep_source]) or {
		panic('an importer cannot read the unchanged interface')
	}
	assert imported.header == dep_header_path
	assert !header_needs_source(imported)
	// The stamp of an import does not describe the sources, so it hands out no
	// source digest that an unchanged-build receipt could trust.
	assert imported.source_digests.len == 0
	// The object of the importer was compiled against this interface.
	assert manager.valid_object_with_metadata_cache('user', [user_source], mut
		dependency_metadata) != none
}

// A generic body is part of the header text, so editing it changes the
// interface: an importer may still read the new header, but its object was
// compiled against the old one.
fn test_interface_identity_changes_with_a_generic_body() {
	root := os.join_path(os.vtmp_dir(), 'v_import_header_generic_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	manager := Manager{
		dir:            os.join_path(root, 'cache')
		enabled:        true
		salt:           'generic interface'
		pkg_probes:     &PkgConfigProbes{}
		source_paths:   &SourcePaths{}
		parsed_sources: &ParsedSources{}
	}
	dep_source := os.join_path(root, 'dep.v')
	dep_text := 'module dep

pub fn identity[T](value T) T {
	return value
}
'
	os.write_file(dep_source, dep_text)!
	dep_header := header_of_source(root, 'dep', dep_text)
	manager.write_header('dep', [dep_source], dep_header)!
	manager.write_stamp('dep', [dep_source], map[string]string{}, 'flags')!
	dep_header_path := manager.entry('dep', [dep_source]).header
	user_source := os.join_path(root, 'user.v')
	user_text := 'module user

import dep

pub fn same[T](value T) T {
	return dep.identity(value)
}
'
	os.write_file(user_source, user_text)!
	manager.write_header('user', [user_source], header_of_source(root, 'user', user_text))!
	manager.write_stamp('user', [user_source], {
		dep_header_path: file_signature(dep_header_path)
	}, 'flags')!

	// The body of a generic function is embedded in the header.
	edited := dep_text.replace('\treturn value\n', "\tprintln('generic')\n\treturn value\n")
	os.write_file(dep_source, edited)!
	edited_header := header_of_source(root, 'dep', edited)
	assert edited_header != dep_header
	assert edited_header.contains("println('generic')")
	// The owner's header file has the new interface before its stamp does.
	os.write_file(dep_header_path, edited_header)!

	mut dependency_metadata := map[string]string{}
	// The stamp was written for the old interface, so it no longer describes the
	// header file, and an importer may not read it...
	assert manager.valid_import_header('dep', [dep_source]) == none
	// ...and no object that was compiled against the old interface serves it.
	assert manager.valid_object_with_metadata_cache('user', [user_source], mut
		dependency_metadata) == none
	// Once the owner publishes the new interface, an importer may read it again.
	manager.write_header('dep', [dep_source], edited_header)!
	assert manager.valid_import_header('dep', [dep_source]) != none
}

// The object of a module is generated from its sources, not from its own
// header: an edit of that header alone, like the dependency signature probe of
// module_cache_declarations_test.v, leaves the object valid. Only the objects
// of importers list the header, as a dependency.
fn test_own_header_edit_keeps_the_object_valid() {
	root := os.join_path(os.vtmp_dir(), 'v_object_own_header_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	manager := Manager{
		dir:            os.join_path(root, 'cache')
		enabled:        true
		salt:           'object own header'
		pkg_probes:     &PkgConfigProbes{}
		source_paths:   &SourcePaths{}
		parsed_sources: &ParsedSources{}
	}
	source := os.join_path(root, 'lib.v')
	os.write_file(source, 'module lib\n\npub fn value() int {\n\treturn 1\n}\n')!
	header := 'module lib\n\npub fn value() int\n'
	manager.write_header('lib', [source], header)!
	manager.write_stamp('lib', [source], map[string]string{}, 'flags')!
	header_path := manager.entry('lib', [source]).header
	assert !os.read_file(manager.entry('lib', [source]).object_stamp)!.contains('interface=')
	user_source := os.join_path(root, 'user.v')
	os.write_file(user_source, 'module user\n\nimport lib\n\npub fn f() int {\n\treturn lib.value()\n}\n')!
	manager.write_stamp('user', [user_source], {
		header_path: file_signature(header_path)
	}, 'flags')!
	assert manager.valid_object('lib', [source]) != none
	assert manager.valid_object('user', [user_source]) != none
	os.write_file(header_path, header + '\n// dependency signature probe\n')!
	assert manager.valid_object('lib', [source]) != none
	assert manager.valid_object('user', [user_source]) == none
}
