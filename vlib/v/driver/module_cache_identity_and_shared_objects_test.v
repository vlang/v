module driver

import os
import v.cmdexec
import v.flat
import v.modulecache
import v.tempname
import v.transform
import v.types

fn test_cached_collision_identity_requires_a_valid_header_for_the_same_sources() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_collision_identity_${os.getpid()}')
	saved := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	defer {
		if value := saved {
			os.setenv('V3CACHE', value, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	for mode in ['valid', 'disabled', 'missing', 'corrupt', 'stale', 'other_directory'] {
		source := os.join_path(root, mode, 'first', 'internal', 'internal.v')
		other := os.join_path(root, mode, 'second', 'internal', 'internal.v')
		os.mkdir_all(os.dir(source))!
		os.mkdir_all(os.dir(other))!
		os.write_file(source, 'module internal\npub fn value() int { return 1 }\n')!
		os.write_file(other, 'module internal\npub fn value() int { return 2 }\n')!
		writer := modulecache.new_manager(root, mode, true, '', '')
		entry := writer.write_header('internal', [source], 'module internal\npub fn value() int\n')!
		if mode == 'missing' {
			os.rm(entry.header)!
		} else if mode == 'corrupt' {
			os.write_file(entry.header, 'not a cached interface')!
		} else if mode == 'stale' {
			os.write_file(source, 'module internal\npub fn different() string { return "changed" }\n')!
		}
		reader := modulecache.new_manager(root, mode, mode != 'disabled', '', '')
		files := if mode == 'other_directory' { [other] } else { [source] }
		assert v3_cached_collision_identity(&reader, 'first.internal', 'internal', files) == if mode == 'valid' {
			'internal'
		} else {
			'first.internal'
		}, mode
		// A module already using its full name never adopts another identity.
		assert v3_cached_collision_identity(&reader, 'first.internal', 'first.internal', files) == 'first.internal'
	}
}

fn legacy_merge_monomorph_cache_specs(cached []transform.MonomorphCacheSpec, generated []transform.MonomorphCacheSpec) []transform.MonomorphCacheSpec {
	mut by_key := map[string]transform.MonomorphCacheSpec{}
	for specs in [cached, generated] {
		for spec in specs {
			key := '${spec.decl_key}\x00${spec.module}\x00${spec.args_text().join('\x1f')}'
			by_key[key] = spec
		}
	}
	mut keys := by_key.keys()
	keys.sort()
	mut merged := []transform.MonomorphCacheSpec{}
	for key in keys {
		merged << by_key[key]
	}
	return merged
}

fn test_merge_monomorph_cache_specs_uses_numeric_identity_and_legacy_output_order() {
	// Deliberately intern in the opposite order from the emitted spelling order.
	z_type := flat.source_type_id('SpecMergeZ')
	a_type := flat.source_type_id('SpecMergeA')
	mut specs := []transform.MonomorphCacheSpec{}
	for name in ['z', 'a'] {
		for mod in ['second', 'first'] {
			for ids in [[z_type], [a_type], [a_type, z_type], []u32{}] {
				specs << transform.MonomorphCacheSpec{
					decl_key: name
					module:   mod
					args:     flat.TypeTextList{ ids: ids }
				}
			}
		}
	}
	cached := specs.clone()
	mut generated := specs.clone()
	generated.reverse_in_place()
	assert merge_monomorph_cache_specs(cached, generated) == legacy_merge_monomorph_cache_specs(cached, generated)
	assert merge_monomorph_cache_specs([], []) == []transform.MonomorphCacheSpec{}
}

fn test_merge_monomorph_cache_specs_preserves_serialized_key_last_writer() {
	// The old output-key delimiter can also occur inside an interned spelling.
	// Preserve its last-writer rule at the serialization boundary.
	joined := transform.MonomorphCacheSpec{
		decl_key: 'same'
		module:   'same'
		args:     flat.TypeTextList.from_names(['SpecMergeA\x1fSpecMergeB'])
	}
	split := transform.MonomorphCacheSpec{
		decl_key: 'same'
		module:   'same'
		args:     flat.TypeTextList.from_names(['SpecMergeA', 'SpecMergeB'])
	}
	for specs in [[joined, split, joined], [split, joined, split]] {
		cached := specs[..2]
		generated := specs[2..]
		assert merge_monomorph_cache_specs(cached, generated) == legacy_merge_monomorph_cache_specs(cached, generated)
	}
}

// The object of a cached module is found under the implementer lists that the
// code of the module can depend on. These tests give module_signature() the
// signature of a program and the modules that the code of one module can name.

const scope_signature = [
	'IError=Error,MessageError,io.Eof,MyErr',
	'Shape=Circle,Square',
	'io.Reader=io.BufferedReader,os.File,Feed',
	'io.Writer=os.File',
	'log.Logger=log.Log',
	'#module Circle=main',
	'#module Error=builtin',
	'#module Feed=main',
	'#module IError=builtin',
	'#module MessageError=builtin',
	'#module MyErr=main',
	'#module Shape=main',
	'#module Square=main',
].join('\n')

fn test_interface_scope_module_facts_keep_exact_numeric_names_and_last_value() {
	short_id := flat.source_type_id('DriverScopeNumeric')
	generic_id := flat.source_type_id('DriverScopeNumeric[int]')
	scopes := parse_v3_interface_scopes('#module DriverScopeNumeric=first\n#module DriverScopeNumeric=second\n#module DriverScopeNumeric[int]=generic\n#module EmptyOwner=')
	assert scopes.modules[short_id] == 'second'
	assert scopes.modules[generic_id] == 'generic'
	assert scopes.declaring_module(short_id) == 'second'
	assert scopes.declaring_module(generic_id) == 'generic'
	assert scopes.declaring_module(flat.source_type_id('EmptyOwner')) == ''
	assert scopes.declaring_module(flat.source_type_id('UnknownDriverScopeNumeric')) == '?'
}

fn visible_modules(names ...string) map[string]bool {
	mut visible := map[string]bool{}
	visible['builtin'] = true
	for name in names {
		visible[name] = true
	}
	return visible
}

fn test_module_signature_holds_the_interfaces_of_the_visible_modules() {
	scopes := parse_v3_interface_scopes(scope_signature)
	assert flat.TypeTextList{ ids: scopes.names }.names() == ['IError', 'Shape', 'io.Reader',
		'io.Writer', 'log.Logger']
	// `builtin` sees its own interface, and neither those of the modules that it
	// does not import nor the one of the program.
	assert scopes.module_signature(visible_modules()) == 'IError=Error,MessageError,io.Eof,MyErr'
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
	].join('\n')
	assert scopes.module_signature(visible_modules('io', 'os', 'log')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
		'log.Logger=log.Log',
	].join('\n')
}

fn test_module_signature_does_not_change_with_the_interfaces_of_the_program() {
	scopes := parse_v3_interface_scopes(scope_signature)
	other := parse_v3_interface_scopes(scope_signature.replace('Shape=Circle,Square', 'Shape=Circle,Square,Triangle') +
		'\nPlugin=Circle\n#module Plugin=main\n#module Triangle=main')
	for visible in [visible_modules(), visible_modules('io'), visible_modules('io', 'os', 'log')] {
		assert scopes.module_signature(visible) == other.module_signature(visible)
	}
}

fn test_module_signature_changes_with_an_implementer_of_a_visible_interface() {
	scopes := parse_v3_interface_scopes(scope_signature)
	other := parse_v3_interface_scopes(scope_signature.replace('io.Writer=os.File', 'io.Writer=os.File,Sink') +
		'\n#module Sink=main')
	assert scopes.module_signature(visible_modules()) == other.module_signature(visible_modules())
	assert scopes.module_signature(visible_modules('io')) != other.module_signature(visible_modules('io'))
}

fn test_builtin_object_signature_does_not_depend_on_error_implementers() {
	signature := scope_signature + '\n#reach MyErr=Shape'
	scopes := parse_v3_interface_scopes(signature)
	other := parse_v3_interface_scopes(signature.replace('IError=Error,MessageError,io.Eof,MyErr',
		'IError=Error,MessageError,io.Eof,OtherErr').replace('Shape=Circle,Square',
		'Shape=Circle,Square,Triangle') + '\n#module OtherErr=main\n#reach OtherErr=Shape')
	assert scopes.object_signature(visible_modules(), true) == '#builtin IError=Error=1938660593,MessageError=71273906'
	assert scopes.object_signature(visible_modules(), true) == other.object_signature(visible_modules(), true)
	// Imported module objects can inspect error payloads and retain their scope.
	assert scopes.module_signature(visible_modules()) != other.module_signature(visible_modules())
	// Other visible interfaces still affect the bundle's generated helpers.
	changed_reader := parse_v3_interface_scopes(signature.replace('io.Reader=io.BufferedReader,os.File,Feed',
		'io.Reader=io.BufferedReader,os.File,Feed,OtherReader'))
	assert scopes.object_signature(visible_modules('io'), true) != changed_reader.object_signature(visible_modules('io'), true)
	// A project module named `hash` is not the builtin bundle.
	state := V3ModuleCacheState{}
	assert v3_cached_object_alias_signature('', scopes, state, ['hash'], []) != v3_cached_object_alias_signature('', other, state, [
		'hash',
	], [])
}

fn test_builtin_object_signature_retains_error_dispatch_collisions() {
	// These names have the same dispatch hashes as Error, MessageError and None__.
	for builtin_name, colliding_name in {
		'Error':        'ABuecGy'
		'MessageError': 'A8n7fFM'
		'None__':       'AH8ogMV'
	} {
		builtin_id := flat.source_type_id(builtin_name)
		collision_id := flat.source_type_id(colliding_name)
		ids := types.stable_interface_type_ids([collision_id, builtin_id])
		assert ids[builtin_id] != types.stable_interface_type_ids([builtin_id])[builtin_id]
		original := 'IError=${builtin_name}\n#module ${builtin_name}=builtin\n#module IError=builtin'
		scopes := parse_v3_interface_scopes(original)
		changed := parse_v3_interface_scopes(original.replace('IError=${builtin_name}',
			'IError=${colliding_name},${builtin_name}') + '\n#module ${colliding_name}=main')
		assert scopes.object_signature(visible_modules(), true) != changed.object_signature(visible_modules(), true)
		assert changed.object_signature(visible_modules(), true) == changed.module_signature(visible_modules())
	}
	unknown := parse_v3_interface_scopes('IError=Mystery\n#module IError=builtin')
	assert unknown.object_signature(visible_modules(), true) == 'IError=Mystery'
}

// An implementer that the module cannot name brings the interfaces among its fields
// with it: the code that tells the implementers of `io.Reader` apart, to compare or
// to print them, handles the `Shape` inside a `Feed` as well.
fn test_module_signature_follows_the_fields_of_implementers_from_outside() {
	signature := scope_signature + '\n#reach Feed=Shape\n#reach io.BufferedReader=io.Reader\n#reach os.File=log.Logger'
	scopes := parse_v3_interface_scopes(signature)
	assert flat.TypeTextList{ ids: scopes.reach[flat.source_type_id('Feed')] }.names() == ['Shape']
	// `os.File` is not visible from `io`, so its `log.Logger` counts too.
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'Shape=Circle,Square',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
		'log.Logger=log.Log',
	].join('\n')
	// From a module that imports `os`, the fields of `os.File` have types that the
	// module sees anyway; `log` is not among its imports here.
	assert scopes.module_signature(visible_modules('io', 'os')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'Shape=Circle,Square',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
	].join('\n')
	// `builtin` reaches none of this: no implementer of `IError` holds an interface.
	assert scopes.module_signature(visible_modules()) == 'IError=Error,MessageError,io.Eof,MyErr'
}

fn test_module_signature_adds_an_interface_that_implements_a_visible_one() {
	signature := [
		'IError=Error',
		'Stream=Feed',
		'io.Reader=os.File,Stream',
		'#module Error=builtin',
		'#module Feed=main',
		'#module IError=builtin',
		'#module Stream=main',
	].join('\n')
	scopes := parse_v3_interface_scopes(signature)
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error',
		'Stream=Feed',
		'io.Reader=os.File,Stream',
	].join('\n')
}

fn test_module_signature_keeps_every_list_when_a_fact_is_missing() {
	// Nothing says which module declares `Mystery`: every module may see it.
	unknown_owner := parse_v3_interface_scopes('IError=Error\nMystery=Thing\n#module Error=builtin\n#module IError=builtin')
	assert unknown_owner.module_signature(visible_modules()) == 'IError=Error\nMystery=Thing'
	// An implementer reaches an interface that has no list.
	signature := 'IError=Error,MyErr\nShape=Circle\n#module Circle=main\n#module Error=builtin\n#module IError=builtin\n#module MyErr=main\n#module Shape=main\n#reach MyErr=Missing'
	unknown_reach := parse_v3_interface_scopes(signature)
	assert unknown_reach.module_signature(visible_modules()) == signature
}

fn test_interface_scopes_split_generic_names_at_the_right_commas() {
	assert flat.TypeTextList{ ids: v3_split_type_names('a,b[c, d],e[f[g,h]],i') }.names() == [
		'a',
		'b[c, d]',
		'e[f[g,h]]',
		'i',
	]
	assert v3_split_type_names('') == []u32{}
	assert flat.source_type_name(v3_interface_line_name('Box[map[string]int]=Crate')) == 'Box[map[string]int]'
	assert flat.source_type_name(v3_interface_line_name('#module Box=main')) == '#module Box'
	scopes := parse_v3_interface_scopes('lists.Seq[K, V]=lists.Pair[K, V],Mine[int, string]\n#module Mine[int, string]=main\n#reach Mine[int, string]=lists.Seq[K, V]')
	assert flat.TypeTextList{ ids: scopes.names }.names() == ['lists.Seq[K, V]']
	assert scopes.modules[flat.source_type_id('Mine[int, string]')] == 'main'
	assert scopes.declaring_module(flat.source_type_id('lists.Seq[K, V]')) == 'lists'
	assert scopes.module_signature(visible_modules('lists')) == 'lists.Seq[K, V]=lists.Pair[K, V],Mine[int, string]'
	assert scopes.module_signature(visible_modules()) == ''
}

// The object itself is named by the C generated for the module, whatever program
// that C was generated for.
fn test_cached_object_content_signature_depends_on_the_generated_c_only() {
	base := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '', '', '', []string{},
		false, '')
	assert v3_cached_object_content_signature(base, 'aa') != v3_cached_object_content_signature(base,
		'ab')
	prod := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '-O2', '', '',
		[]string{}, false, '')
	assert v3_cached_object_content_signature(base, 'aa') != v3_cached_object_content_signature(prod,
		'aa')
}

fn test_cached_module_objects_keep_implicit_runtimes_and_their_dependencies() {
	mut a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	state := V3ModuleCacheState{
		module_sources:      {
			'builtin':         [@FILE]
			'builtin.closure': [@FILE]
			'sync':            [@FILE]
			'v.embed_file':    [@FILE]
			'os':              [@FILE]
			'support':         [@FILE]
			'unused':          [@FILE]
		}
		bundle_source_paths: {
			a.real_source_path(@FILE): true
		}
		module_dependencies: {
			'builtin.closure': ['support']
		}
	}
	objects := {
		'builtin':         'builtin.o'
		'builtin.closure': 'closure.o'
		'sync':            'sync.o'
		'v.embed_file':    'embed.o'
		'os':              'os.o'
		'support':         'support.o'
		'unused':          'unused.o'
	}
	// Only os is called by the program. Its cached object can also refer to runtime
	// helpers from functions that are absent from the program's used-function set.
	selected := cache_used_object_paths(objects, &map[string]bool{}, 'os__getwd();', tc,
		&state)
	assert selected == ['builtin.o', 'closure.o', 'os.o', 'support.o', 'sync.o', 'embed.o']
}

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
