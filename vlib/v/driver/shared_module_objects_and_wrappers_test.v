module driver

import os
import v.cmdexec
import v.flat
import v.modulecache
import v.tempname
import v.types

fn test_cached_program_prefix_keeps_only_its_reachable_wrappers() ! {
	root := os.join_path(os.vtmp_dir(), 'cached_program_wrappers_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	mut state := V3ModuleCacheState{
		manager:      modulecache.Manager{
			dir:     root
			enabled: true
		}
		bundle_valid: true
	}
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	used := map[string]bool{}
	generated := 'int main_target(int value);
int specialization_target(int value);
int support_target(int value);
int prefix_target(int value);
int imported_target(int value);
/* V3CACHE_PROGRAM_WRAPPERS */
static int main_adapter(int value) { return main_target(value); }
static int specialization_adapter(int value) { return specialization_target(value); }
static int support_adapter(int value) { return support_target(value); }
static int prefix_adapter(int value) { return prefix_target(value); }
static int imported_adapter(int value) { return imported_target(value); }
typedef void (*__v3_callback_identity_fn)(void);
static __v3_callback_identity_fn __v3_callback_identity(__v3_callback_identity_fn __v3_identity_candidate) {
	if (__v3_identity_candidate == (__v3_callback_identity_fn)main_adapter) { return (__v3_callback_identity_fn)main_target; }
	if (__v3_identity_candidate == (__v3_callback_identity_fn)imported_adapter) { return (__v3_callback_identity_fn)imported_target; }
	return __v3_identity_candidate;
}
/* V3CACHE_PROGRAM_WRAPPERS_END */
static int (*prefix_callback)(int) = prefix_adapter;
static int prefix_helper(int value) { return prefix_callback(value); }
/* V3CACHE_BODY_BEGIN */
/* V3CACHE_MODULE __v3_program_specializations */
int specialization(void) { return specialization_adapter(2); }
/* V3CACHE_MODULE __v3_program_support */
int support(void) { return support_adapter(3); }
/* V3CACHE_MODULE main */
int main(void) {
	__v3_callback_identity((__v3_callback_identity_fn)main_adapter);
	return main_adapter(1) + specialization() + support() + prefix_helper(4);
}
/* V3CACHE_MODULE imported */
int imported(void) { return imported_adapter(5); }
/* V3CACHE_BODY_END */
'
	prepared := prepare_v3_module_cache(generated, &used, &used, &tc, '-std=gnu11', '',
		'', '', []string{}, false, '', 'wrappers', unsafe { nil }, mut state)!
	// The executable, saved prefix and declaration plans must agree. A cached
	// module owns imported_adapter; no program unit may retain its stale target.
	for source in [prepared.main_source, prepared.program_prefix_source, prepared.program_declarations,
		prepared.tcc_program_declarations, prepared.tcc_main_source] {
		assert !source.contains('imported_adapter'), source
		for name in ['main_adapter', 'specialization_adapter', 'support_adapter', 'prefix_adapter'] {
			assert source.contains('static int ${name}(int value)'), source
		}
		assert source.contains('static int (*prefix_callback)(int) = prefix_adapter;'), source
		assert source.contains('static int prefix_helper(int value)'), source
		assert source.contains('(__v3_callback_identity_fn)main_adapter) { return'), source
		assert source.contains('\treturn __v3_identity_candidate;'), source
	}
}

const shared_object_probe_dir = os.join_path(os.vtmp_dir(),
	'shared_object_probe_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(shared_object_probe_dir) or {}
}

fn test_shared_compiler_identity_survives_different_v_build_hashes() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_compiler_identity_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'identity.v')
	os.write_file(source, 'import os\nimport v.modulecache\nfn main() { println(modulecache.file_metadata_signature(os.args[1])) }\n')!
	mut identities := []string{}
	for build_hash in ['object_pool_old_build', 'object_pool_new_build'] {
		mut environment := os.environ()
		environment['V_MACOS_V3_VCURRENT_HASH'] = build_hash
		environment['V_MACOS_V3_VHASH'] = build_hash
		environment['VEXE'] = @VEXE
		helper := os.join_path(root, build_hash)
		mut process := os.new_process(@VEXE)
		process.set_environment(environment)
		process.set_args(['-nocache', '-gc', 'none', '-o', helper, source])
		process.set_redirect_stdio()
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		code := process.code
		process.close()
		assert code == 0, output
		result := os.exec([helper, cc])
		assert result.exit_code == 0, result.output
		metadata := result.output.trim_space()
		assert metadata.starts_with(build_hash + ':'), metadata
		identities << v3_shared_file_metadata_identity(metadata)
	}
	assert identities[0] == identities[1], identities.str()
}

fn test_shared_file_identity_checks_contents_without_metadata() ! {
	root := os.join_path(os.vtmp_dir(), 'shared_compiler_no_metadata_${os.getpid()}')
	os.mkdir_all(root)!
	file := os.join_path(root, 'compiler')
	previous := os.getenv_opt('V3_TEST_NO_FILE_METADATA')
	defer {
		if value := previous {
			os.setenv('V3_TEST_NO_FILE_METADATA', value, true)
		} else {
			os.unsetenv('V3_TEST_NO_FILE_METADATA')
		}
		os.rmdir_all(root) or {}
	}
	os.setenv('V3_TEST_NO_FILE_METADATA', file, true)
	os.write_file(file, 'old compiler')!
	before := v3_shared_file_identity(file)
	os.write_file(file, 'new compiler')!
	assert before != v3_shared_file_identity(file)
}

fn test_module_objects_are_reused_across_compiler_configurations() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_module_objects_${os.getpid()}')
	for name in ['old_compiler', 'new_compiler'] { os.mkdir_all(os.join_path(root, name))! }
	defer { os.rmdir_all(root) or {} }
	old := modulecache.Entry{
		object:   os.join_path(root, 'old_compiler', 'sample.o')
		c_source: os.join_path(root, 'old_compiler', 'sample.c')
	}
	updated := modulecache.Entry{
		object:   os.join_path(root, 'new_compiler', 'sample.o')
		c_source: os.join_path(root, 'new_compiler', 'sample.c')
	}
	compiler := V3CachedObjectCompiler{ path: cc }
	state := V3ModuleCacheState{ silent: true }
	source := '#ifndef VALUE\n#define VALUE 42\n#endif\nint shared_value(void) { return VALUE; }\n'
	assert compile_v3_cached_object(compiler, old, source, '', '', '', '', [], false, {
		os.join_path(root, 'old_compiler', 'sample.vh'): 'same interface'
	}, &state, 'sample')!
	assert !compile_v3_cached_object(compiler, updated, source, '', '', '', '', [], false, {
		os.join_path(root, 'new_compiler', 'sample.vh'): 'same interface'
	}, &state, 'sample')!
	assert os.read_file(old.object)! == os.read_file(updated.object)!
	assert_shared_object_value(cc, root, updated.object, 42)!
	// Identical C with different macro flags must be compiled separately.
	assert compile_v3_cached_object(compiler, updated, source, '', '', '', '', ['-DVALUE=17'], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, 17)!
	// The objects were hard links of one file; the other configuration keeps its object.
	assert_shared_object_value(cc, root, old.object, 42)!
	// Updated generated code also gets a new object.
	assert compile_v3_cached_object(compiler, updated, 'int shared_value(void) { return 23; }\n', '', '', '', '', [], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, 23)!
}

fn test_shared_module_objects_validate_native_inputs_and_corruption() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_module_native_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'configuration'))!
	defer { os.rmdir_all(root) or {} }
	// A native header's extension does not make it a generated V interface.
	header := os.join_path(root, 'native.vh')
	os.write_file(header, '#define NATIVE_VALUE 42\n')!
	entry := modulecache.Entry{
		object:   os.join_path(root, 'configuration', 'sample.o')
		c_source: os.join_path(root, 'configuration', 'sample.c')
	}
	compiler := V3CachedObjectCompiler{ path: cc }
	state := V3ModuleCacheState{ silent: true }
	source := '#include "${header}"\nint shared_value(void) { return NATIVE_VALUE; }\n'
	mut dependencies := {
		header: modulecache.file_signature(header)
	}
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert !compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	os.write_file(header, '#define NATIVE_VALUE 17\n')!
	dependencies[header] = modulecache.file_signature(header)
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert_shared_object_value(cc, root, entry.object, 17)!
	pooled := v3_shared_module_object(entry, compiler, v3_cached_c_unit_source(source, false), v3_cached_object_compile_signature(compiler, '', '', '', '', [], false, ''), dependencies)
	os.write_file(pooled.object, 'broken object')!
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert_shared_object_value(cc, root, entry.object, 17)!
	os.write_file(pooled.c_source, 'broken C source')!
	assert compile_v3_cached_object(compiler, entry, source, '', '', '', '', [], false, dependencies, &state, 'sample')!
	assert_shared_object_value(cc, root, entry.object, 17)!
}

fn test_shared_module_objects_ignore_unused_build_hash_literals() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'shared_module_literals_${os.getpid()}')
	for name in ['old_compiler', 'new_compiler'] { os.mkdir_all(os.join_path(root, name))! }
	defer { os.rmdir_all(root) or {} }
	old := modulecache.Entry{
		object:   os.join_path(root, 'old_compiler', 'sample.o')
		c_source: os.join_path(root, 'old_compiler', 'sample.c')
	}
	updated := modulecache.Entry{
		object:   os.join_path(root, 'new_compiler', 'sample.o')
		c_source: os.join_path(root, 'new_compiler', 'sample.c')
	}
	compiler := V3CachedObjectCompiler{ path: cc }
	state := V3ModuleCacheState{ silent: true }
	prefix := 'typedef struct { const char *str; int len; int is_lit; } string;\n'
	old_literal := 'static const string _v3_lit_old = { "old hash", 8, 1 };\n'
	new_literal := 'static const string _v3_lit_new = { "new hash", 8, 1 };\n'
	body := 'int shared_value(void) { return 42; }\n'
	assert compile_v3_cached_object(compiler, old, prefix + old_literal + body, '', '', '', '', [], false, {}, &state, 'sample')!
	assert !compile_v3_cached_object(compiler, updated, prefix + new_literal + body, '', '', '', '', [], false, {}, &state, 'sample')!
	assert os.read_file(old.c_source)! == os.read_file(updated.c_source)!
	assert_shared_object_value(cc, root, updated.object, 42)!
	// A module that actually returns the build hash must retain the new literal.
	assert compile_v3_cached_object(compiler, updated, prefix + new_literal + 'int shared_value(void) { return _v3_lit_new.str[0]; }\n', '', '', '', '', [], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, int(`n`))!
	assert compile_v3_cached_object(compiler, updated, prefix + old_literal + 'int shared_value(void) { return _v3_lit_old.str[0]; }\n', '', '', '', '', [], false, {}, &state, 'sample')!
	assert_shared_object_value(cc, root, updated.object, int(`o`))!
}

fn shared_object_probe(cc string) !string {
	object := os.join_path(shared_object_probe_dir, 'probe.o')
	if os.is_file(object) {
		return object
	}
	os.mkdir_all(shared_object_probe_dir)!
	source := os.join_path(shared_object_probe_dir, 'probe.c')
	os.write_file(source, '#include <stdio.h>\nint shared_value(void);\nint main(void) { printf("%d\\n", shared_value()); return 0; }\n')!
	build := cmdexec.run(cc, ['-c', source, '-o', object])
	assert build.exit_code == 0, build.output
	return object
}

fn assert_shared_object_value(cc string, root string, object string, expected int) ! {
	probe := shared_object_probe(cc)!
	program := os.join_path(root, 'program')
	build := cmdexec.run(cc, [probe, object, '-o', program])
	assert build.exit_code == 0, build.output
	run := os.exec([program])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == expected.str(), run.output
}

// The bundled TinyCC answers `--version` the same while its file is unchanged, so
// the answer is recorded; the compiler identity is the one that asking gives.
fn test_bundled_tinycc_version_is_recorded_with_its_identity() {
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_executable(tcc) {
		return
	}
	path := os.real_path(tcc)
	asked := cmdexec.run(path, ['--version'])
	if asked.exit_code != 0 {
		return
	}
	first := v3_c_compiler_version(path, @VEXEROOT)
	second := v3_c_compiler_version(path, @VEXEROOT)
	assert first.exit_code == 0 && second.exit_code == 0
	assert first.output == asked.output
	assert second.output == asked.output
	marker := v3_tcc_probe_marker('version', path, ['--version'], @VEXEROOT)
	if marker.len > 0 {
		assert os.read_file(marker) or { '' } == '0\n${asked.output}'
	}
}

fn test_cache_file_placement_replaces_files_and_reports_failures() ! {
	root := os.join_path(os.vtmp_dir(), 'cache_file_placement_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	destination := os.join_path(root, 'sample.o')
	os.write_file(destination, 'old object')!
	link := os.join_path(root, 'shared.o')
	os.link(destination, link)!
	temporary := os.join_path(root, 'sample.o.tmp')
	os.write_file(temporary, 'new object')!
	v3_place_cache_file(temporary, destination)!
	assert os.read_file(destination)! == 'new object'
	assert !os.exists(temporary)
	// The destination gets another file: a hard link of the old one keeps its contents.
	assert os.read_file(link)! == 'old object'
	// A move that fails does not leave another file in place as if it were the new one.
	mut failed := false
	v3_place_cache_file(os.join_path(root, 'missing.o'), destination) or { failed = true }
	assert failed
}
