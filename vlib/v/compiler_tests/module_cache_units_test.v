import os
import v.compiler_tests.module_cache_fixture { begin_module_cache_tests, changed_module_cache_objects, compile_module_cache_project, create_module_cache_shipped_project, end_module_cache_tests, module_cache_artifact, module_cache_compiler, module_cache_object_hashes, run_module_cache_binary, write_module_cache_file }
import v.flat
import v.modulecache
import v.types

fn testsuite_begin() {
	begin_module_cache_tests()
}

fn testsuite_end() {
	end_module_cache_tests()
}

fn test_cached_source_signatures_revalidate_changed_inputs() {
	root := os.join_path(os.temp_dir(), 'v3_source_signature_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	manager := modulecache.new_manager(root, 'source-signature-metadata', true, '', '')
	assert manager.ensure_dir()

	source := os.join_path(root, 'foo.v')
	write_module_cache_file(root, 'foo.v', 'module foo\n\npub fn value() int { return 1 }\n')
	manager.write_header('foo', [source], 'module foo\n') or { panic(err) }
	_ := manager.valid_header('foo', [source]) or {
		assert false, 'an unchanged source should retain its cached header'
		return
	}
	// Change the size as well as the contents so this exercises metadata
	// revalidation on filesystems whose timestamp precision is coarse.
	write_module_cache_file(root, 'foo.v', 'module foo\n\npub fn value() int { return 22 }\n')
	if _ := manager.valid_header('foo', [source]) {
		assert false, 'source metadata changes must trigger full content revalidation'
	}

	env_name := 'V3_SOURCE_SIGNATURE_TEST_${os.getpid()}'
	os.setenv(env_name, 'first', true)
	defer {
		os.unsetenv(env_name)
	}
	write_module_cache_file(root, 'env.v', "module envmod\n\nconst value = \$env('${env_name}')\n")
	env_source := os.join_path(root, 'env.v')
	manager.write_header('envmod', [env_source], 'module envmod\n') or { panic(err) }
	os.setenv(env_name, 'second', true)
	if _ := manager.valid_header('envmod', [env_source]) {
		assert false, 'compile-time environment changes must invalidate cached signatures'
	}

	write_module_cache_file(root, 'nested/vmod.v', 'module vmod\n\npub const root = @VMODROOT\n')
	vmod_source := os.join_path(root, 'nested', 'vmod.v')
	manager.write_header('vmod', [vmod_source], 'module vmod\n') or { panic(err) }
	write_module_cache_file(root, 'v.mod', "Module {\n\tname: 'cache_test'\n}\n")
	if _ := manager.valid_header('vmod', [vmod_source]) {
		assert false, 'a newly discovered v.mod must invalidate cached signatures'
	}

	quoted_build_source := os.join_path(root, 'quoted_build.v')
	write_module_cache_file(root, 'quoted_build.v',
		"module quoted_build\n\npub const marker = '@BUILD_DATE'\n")
	first_build_manager := modulecache.new_manager(root, 'quoted-build-pseudo', true, 'first',
		'stable-version')
	second_build_manager := modulecache.new_manager(root, 'quoted-build-pseudo', true, 'second',
		'stable-version')
	assert first_build_manager.ensure_dir()
	first_build_manager.write_header('quoted_build', [quoted_build_source], 'module quoted_build\n') or {
		panic(err)
	}
	_ := second_build_manager.valid_header('quoted_build', [quoted_build_source]) or {
		assert false, 'pseudo-variable text inside a string must not invalidate cached signatures'
		return
	}

	actual_build_source := os.join_path(root, 'actual_build.v')
	write_module_cache_file(root, 'actual_build.v',
		'module actual_build\n\npub const marker = @BUILD_DATE\n')
	first_build_manager.write_header('actual_build', [actual_build_source], 'module actual_build\n') or {
		panic(err)
	}
	if _ := second_build_manager.valid_header('actual_build', [actual_build_source]) {
		assert false, 'actual build pseudo-variable changes must invalidate cached signatures'
	}

	interpolated_build_source := os.join_path(root, 'interpolated_build.v')
	write_module_cache_file(root, 'interpolated_build.v',
		"module interpolated_build\n\npub const marker = 'built \${@BUILD_TIMESTAMP}'\n")
	first_build_manager.write_header('interpolated_build', [interpolated_build_source],
		'module interpolated_build\n') or { panic(err) }
	if _ := second_build_manager.valid_header('interpolated_build', [
		interpolated_build_source,
	])
	{
		assert false, 'interpolated build pseudo-variable changes must invalidate cached signatures'
	}

	interpolated_root_source := os.join_path(root, 'interpolated_root', 'root.v')
	write_module_cache_file(root, 'interpolated_root/root.v',
		"module interpolated_root\n\npub const marker = 'root \${@VMODROOT}'\n")
	manager.write_header('interpolated_root', [interpolated_root_source],
		'module interpolated_root\n') or { panic(err) }
	write_module_cache_file(root, 'interpolated_root/v.mod',
		"Module {\n\tname: 'interpolated_root'\n}\n")
	if _ := manager.valid_header('interpolated_root', [interpolated_root_source]) {
		assert false, 'interpolated root pseudo-variable changes must invalidate cached signatures'
	}
}

fn test_cached_object_accepts_recorded_dependency_superset() {
	root := os.join_path(os.temp_dir(), 'v3_module_cache_dependency_superset_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	old_cache := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', root, true)
	defer {
		if value := old_cache {
			os.setenv('V3CACHE', value, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'foo.v')
	first_dependency := os.join_path(root, 'first.h')
	extra_dependency := os.join_path(root, 'extra.h')
	new_dependency := os.join_path(root, 'new.h')
	write_module_cache_file(root, 'foo.v', 'module foo')
	write_module_cache_file(root, 'first.h', '#define FIRST 1')
	write_module_cache_file(root, 'extra.h', '#define EXTRA 1')
	write_module_cache_file(root, 'new.h', '#define NEW 1')
	manager := modulecache.new_manager(root, 'dependency-superset', true, '', '')
	assert manager.ensure_dir()
	compile_signature := 'flags'
	recorded_inputs := {
		first_dependency: modulecache.file_signature(first_dependency)
		extra_dependency: modulecache.file_signature(extra_dependency)
	}
	entry := manager.object_publish_entry('foo', [source], compile_signature, recorded_inputs)
	os.write_file(entry.object, '') or { panic(err) }
	manager.write_object_stamp(entry, 'foo', [source], recorded_inputs, compile_signature) or {
		panic(err)
	}
	_ := manager.valid_object_for_compile_signature('foo', [source], compile_signature, {
		first_dependency: modulecache.file_signature(first_dependency)
	}) or {
		assert false, 'a recorded dependency superset should remain valid'
		return
	}
	stamp := os.read_file(entry.object_stamp) or { panic(err) }
	dependency_lines := stamp.split_into_lines().filter(it.starts_with('dependency='))
	assert dependency_lines.len == 2
	assert dependency_lines.all(it.count('\t') == 2)
	if _ := manager.valid_object_for_compile_signature('foo', [source], compile_signature, {
		first_dependency: modulecache.file_signature(first_dependency)
		new_dependency:   modulecache.file_signature(new_dependency)
	})
	{
		assert false, 'a newly discovered dependency must invalidate the object'
	}
	write_module_cache_file(root, 'first.h', '#define FIRST 2')
	if _ := manager.valid_object_for_compile_signature('foo', [source], compile_signature, {
		first_dependency: modulecache.file_signature(first_dependency)
	})
	{
		assert false, 'a changed dependency must invalidate the object'
	}
}

fn test_module_cache_split_uses_marker_lines() {
	source := 'static string marker = {"/* V3CACHE_BODY_BEGIN */", 24};\n#ifdef __cplusplus\nextern "C" {\n#endif\nextern int cached_api(void *);\n#ifdef __cplusplus\n}\n#endif\n/* V3CACHE_BODY_BEGIN */\n/* V3CACHE_MODULE main */\nint main(void) { return 0; }\n/* V3CACHE_BODY_END */\n'
	split := modulecache.split_generated_c(source) or { panic(err) }
	assert split.prefix.contains('static string marker')
	assert split.modules['main'].contains('int main(void)')
	header := modulecache.declaration_header(split.prefix)
	assert header.contains('extern "C" {')
	assert header.contains('extern int cached_api(void *);')
	assert !header.contains('extern extern "C"')
}

fn test_module_cache_split_ignores_module_marker_text() {
	source := '/* V3CACHE_BODY_BEGIN */\n/* V3CACHE_MODULE main */\nstatic string marker = {"/* V3CACHE_MODULE fake */", 25};\nint main(void) { return 0; }\n/* V3CACHE_BODY_END */\n'
	split := modulecache.split_generated_c(source) or { panic(err) }
	assert split.modules.len == 1
	assert 'fake' !in split.modules
	assert split.modules['main'].contains('"/* V3CACHE_MODULE fake */"')
	assert split.modules['main'].contains('int main(void)')
}

fn test_module_cache_declaration_header_ignores_directive_marker_text() {
	prefix := 'static string marker = {"/* V3CACHE_LATE_DIRECTIVES_BEGIN */", 35, 1};
/* V3CACHE_LATE_DIRECTIVES_BEGIN */
#include <stdint.h>
/* V3CACHE_LATE_DIRECTIVES_END */
int cached_value = 1;
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('static string marker = {"/* V3CACHE_LATE_DIRECTIVES_BEGIN */", 35, 1};')
	assert header.contains('extern int cached_value;')
}

fn test_module_cache_declaration_header_preserves_preprocessor_after_comment() {
	prefix := '/* embedded header */\n#ifndef CACHED_HEADER\n#define CACHED_HEADER\ntypedef struct Cached { int value; } Cached;\n#endif\n'
	header := modulecache.declaration_header(prefix)
	assert header.contains('/* embedded header */\n#ifndef CACHED_HEADER')
	assert !header.contains('extern #ifndef')
}

fn test_module_cache_declaration_header_keeps_directives_in_pending_declaration() {
	prefix := 'int cached_call(
#ifdef CACHED_EXTRA_PARAMETER
	int extra,
#endif
	int value
);
'
	header := modulecache.declaration_header(prefix)
	assert header.count('int cached_call(') == 1, header
	assert header.contains(prefix), header
}

fn test_module_cache_declaration_header_ignores_semicolons_inside_block_comments() {
	prefix := '/*
revision history:
  feature works again;
  #ifdef text inside the comment
  another fix;
*/
int value = 1;
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('extern int value;')
	assert !header.contains('extern feature')
	assert !header.contains('extern another')
	assert !header.contains('#ifdef text')
	assert !modulecache.c_source_has_static_storage(prefix)
}

fn test_module_cache_declaration_header_handles_extern_c_and_trailing_comments() {
	prefix := '#ifdef __cplusplus
extern "C" {
#endif
int cached_fn(int value); // public API
typedef struct
{
	float x;
	float y;
} CachedPoint;
#ifdef __cplusplus
} // extern "C"
#endif
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('extern "C" {')
	assert header.contains('int cached_fn(int value); // public API')
	assert header.contains('float x;\n\tfloat y;\n} CachedPoint;')
	assert !header.contains('typedef struct;')
	assert header.contains('} // extern "C"')
}

fn test_module_cache_declaration_header_keeps_macro_function_conditionals_bounded() {
	prefix := '#if defined(CACHED_EMSCRIPTEN)
EM_JS(void, cached_js_fn, (void), {
	if (Module.value) {
		Module.value++;
	}
})
#endif
#if defined(CACHED_WINDOWS)
void cached_windows_fn(bool enabled) {
#if defined(CACHED_OPTION)
	if (enabled) {
		cached_js_fn();
	}
#endif
}
#endif
int cached_after(void) {
	return 1;
}
'
	header := modulecache.declaration_header(prefix)
	assert header.count('#endif') == 2
	assert header.contains('void cached_windows_fn(bool enabled);')
	assert header.contains('int cached_after(void);')
	assert !header.contains('extern Module.value')
	assert !header.contains('extern return 1')
}

fn test_module_cache_declaration_header_keeps_native_headers_without_implementations() {
	prefix := 'int generated_state = 1;
/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */
#define SOKOL_APP_IMPL
#define STB_IMAGE_IMPLEMENTATION
#define FEATURE_FLAG
/* Usage:
   #define STB_IMAGE_IMPLEMENTATION
*/
typedef struct NativeType { int value; } NativeType;
#ifdef SOKOL_APP_IMPL
int native_implementation(void) { return 1; }
#endif
/* V3CACHE_NATIVE_DIRECTIVES_END */
/* V3CACHE_SOURCE_DIRECTIVES_BEGIN */
int native_source_body(void) { return 2; }
/* V3CACHE_SOURCE_DIRECTIVES_END */
int generated_fn(void) { return 3; }
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('extern int generated_state;')
	assert header.contains('typedef struct NativeType { int value; } NativeType;')
	assert header.contains('#define FEATURE_FLAG')
	assert header.contains('/* Usage:\n   #define STB_IMAGE_IMPLEMENTATION\n*/')
	assert header.contains('/* v3 cache omitted SOKOL_APP_IMPL */')
	assert header.contains('/* v3 cache omitted STB_IMAGE_IMPLEMENTATION */')
	assert !header.contains('static /* v3 cache omitted')
	assert !header.contains('#define SOKOL_APP_IMPL')
	assert header.count('#define STB_IMAGE_IMPLEMENTATION') == 1
	assert !header.contains('native_source_body')
	assert header.contains('int generated_fn(void);')
}

fn test_module_cache_native_header_conditional_functions_become_declarations() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */
#if defined(CACHED_GL)
int cached_readback(int value) {
	return value;
}
#else
int cached_readback(int value) {
	return -value;
}
#endif
/* V3CACHE_NATIVE_DIRECTIVES_END */
'
	header := modulecache.declaration_header(prefix)
	assert header.count('static int cached_readback(int value) {') == 2
	assert header.contains('return value')
	assert header.contains('return -value')
}

fn test_module_cache_native_header_localizes_split_brace_functions() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */
int cached_readback(int value)
{
	return value;
}
int cached_sum(
	int left,
	int right
)
{
	return left + right;
}
__attribute__((visibility("default"))) int cached_attributed(void)
{
	return 42;
}
int cached_apply(int (*cb)(int), int value)
{
	return cb(value);
}
/* V3CACHE_NATIVE_DIRECTIVES_END */
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('static int cached_readback(int value)\n{'), header
	assert header.contains('static int cached_sum(\n\tint left,\n\tint right\n)\n{'), header
	assert header.contains('static __attribute__((visibility("default"))) int cached_attributed(void)\n{'), header
	assert header.contains('static int cached_apply(int (*cb)(int), int value)\n{'), header
}

fn test_cached_cgen_dependency_inputs_restore_only_allowed_groups() {
	root := os.join_path(os.temp_dir(), 'v3_cgen_dependency_restore_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	manager := modulecache.new_manager(root, 'cgen-dependency-restore', true, '', '')
	assert manager.ensure_dir()
	write_module_cache_file(root, 'main.v', 'println(1)\n')
	source := os.join_path(root, 'main.v')
	dependencies := {
		'fixed':                      'fixed-signature'
		'external:main:/tmp/input.h': 'external-signature'
	}
	manager.write_cgen([source], 'generation', dependencies, 'generated C', 'metadata') or {
		panic(err)
	}
	restored := manager.cached_cgen_dependency_inputs([source], 'generation', {
		'fixed': 'fixed-signature'
	}, ['external:']) or {
		assert false, 'matching fixed dependencies should restore the allowed group'
		return
	}
	assert restored == {
		'external:main:/tmp/input.h': 'external-signature'
	}
	if _ := manager.cached_cgen_dependency_inputs([source], 'generation', {
		'fixed': 'changed-signature'
	}, ['external:'])
	{
		assert false, 'changed fixed dependencies must reject the cached manifest'
	}
	if _ := manager.cached_cgen_dependency_inputs([source], 'generation', map[string]string{}, [
		'external:',
	])
	{
		assert false, 'unaccounted fixed dependencies must reject the cached manifest'
	}
}

fn test_module_cache_declaration_header_keeps_column_zero_inner_block_closes() {
	prefix := 'int cached_nested(int value) {
if (value) {
	value++;
}
return value;
}
int cached_after(void) {
	return 1;
}
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('int cached_nested(int value);'), header
	assert header.contains('int cached_after(void);'), header
	assert !header.contains('extern return value'), header
}

fn test_module_cache_declaration_header_bounds_raw_conditional_branches() {
	prefix := '#if defined(CACHED_BRANCH)
int cached_branch(bool enabled) {
#if defined(CACHED_POSITIVE)
	if (enabled) {
#else
	if (!enabled) {
#endif
		return 1;
	}
}
#endif
int cached_after_branch(void) {
	return 2;
}
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('int cached_branch(bool enabled);'), header
	assert header.contains('int cached_after_branch(void);'), header
	assert header.count('#endif') == 1, header
}

fn test_module_cache_static_inline_attributes_are_not_storage() {
	source := 'static __inline void atomic_fence(int order __attribute__((unused))) {\n\t(void)order;\n}\n'
	assert !modulecache.c_source_has_static_storage(source)
	assert modulecache.c_source_has_static_storage('static int helper(void) {\n\treturn 1;\n}\n')
	assert modulecache.c_source_has_static_storage('static int state = 1;\n')
	assert modulecache.c_source_has_static_storage('static inline int next(void) {\n\tstatic int state;\n\treturn ++state;\n}\n')
	identifiers, complete :=
		modulecache.c_source_static_variable_identifiers('static int state = 1;\nstatic int helper(void) {\n\treturn 1;\n}\n')
	assert identifiers['state']
	assert !identifiers['helper']
	assert complete
	_, attributes_complete :=
		modulecache.c_source_static_variable_identifiers('static int __attribute__((unused)) state = 1;\n')
	assert !attributes_complete
	commented_identifiers, commented_complete :=
		modulecache.c_source_static_variable_identifiers('static int cached_state; // retained storage\n')
	assert commented_identifiers['cached_state']
	assert commented_complete
	function_identifiers :=
		modulecache.c_source_function_identifiers('static __attribute__((noinline)) int cached_helper(void) {\n\treturn 1;\n}\n')
	assert function_identifiers['cached_helper']
	assert !function_identifiers['__attribute__']
	static_function_identifiers, static_functions_complete :=
		modulecache.c_source_static_function_identifiers_with_status('static int local_helper(void) { return 1; }\nint exported_helper(void) { return local_helper(); }\n')
	assert static_functions_complete
	assert static_function_identifiers['local_helper']
	assert !static_function_identifiers['exported_helper']
	macro_function_identifiers, macro_functions_complete :=
		modulecache.c_source_function_identifiers_with_status('#define LOCAL_FN(name) static int name(void)\nstatic int state;\nLOCAL_FN(helper) {\n\treturn state;\n}\n')
	assert macro_function_identifiers['LOCAL_FN']
	assert !macro_functions_complete
}

fn test_module_cache_declaration_header_keeps_directives_inside_static_inline_functions() {
	prefix := 'static inline void *aligned_alloc_for_target(void) {
#ifdef _WIN32
	return _aligned_malloc(16, 16);
#else
	return malloc(16);
#endif
}
'
	header := modulecache.declaration_header(prefix)
	assert header.contains('static inline void *aligned_alloc_for_target(void) {\n#ifdef _WIN32')
	assert header.contains('#else\n\treturn malloc(16);\n#endif\n}')
}

fn test_module_cache_declaration_header_keeps_directives_inside_type_blocks() {
	prefix := 'typedef struct CachedConditional {
#ifdef CACHED_WIDE_FIELD
	long value;
#else
	int value;
#endif
} CachedConditional;
'
	header := modulecache.declaration_header(prefix)
	assert header.contains(prefix), header
}

fn module_cache_string_symbol(value string) string {
	mut hash := u64(1469598103934665603)
	for c in value.bytes() {
		hash = (hash ^ u64(c)) * u64(1099511628211)
	}
	return '_v3_lit_${value.len}_${hash.hex()}'
}

fn test_module_cache_materializes_cached_body_string_definitions() {
	stable_symbol := module_cache_string_symbol('stable')
	before_symbol := module_cache_string_symbol('before')
	after_symbol := module_cache_string_symbol('after')
	stable_definition := 'static const string ${stable_symbol} = {(u8*)"stable", 6, 1};'
	before_definition := 'static const string ${before_symbol} = {(u8*)"before", 6, 1};'
	after_definition := 'static const string ${after_symbol} = {(u8*)"after", 5, 1};'
	cached := '// V3CACHE_BASELINE ${stable_definition}\n// V3CACHE_BASELINE ${before_definition}\n/* V3CACHE_BODY_BEGIN */\nconsume(${stable_symbol});\nconsume(${before_symbol});\n'
	materialized := modulecache.materialize_cached_body_string_definitions(cached)
	assert materialized.contains(stable_definition)
	assert materialized.contains(before_definition)
	assert !materialized.contains('// V3CACHE_BASELINE')
	with_actual := modulecache.materialize_cached_body_string_definitions(before_definition + '\n' +
		cached)
	assert with_actual.count(before_definition) == 1
	rewritten := modulecache.rewrite_cached_runtime_strings(materialized, ['stable', 'before'], [
		'stable',
		'after',
	]) or { panic('runtime string rewrite failed') }
	assert rewritten.contains(stable_definition)
	assert rewritten.contains(after_definition)
	assert !rewritten.contains(before_definition)
}

fn test_module_cache_string_symbol_rewrite_handles_swapped_literals() {
	alpha_symbol := module_cache_string_symbol('alpha')
	beta_symbol := module_cache_string_symbol('beta')
	alpha_definition := 'static const string ${alpha_symbol} = {(u8*)"alpha", 5, 1};'
	beta_definition := 'static const string ${beta_symbol} = {(u8*)"beta", 4, 1};'
	source := '${alpha_definition}\n${beta_definition}\n/* V3CACHE_BODY_BEGIN */\nconsume(${alpha_symbol});\nconsume(${beta_symbol});\n'
	rewritten := modulecache.rewrite_cached_runtime_strings(source, ['alpha', 'beta'], [
		'beta',
		'alpha',
	]) or { panic('runtime string rewrite failed') }
	body := rewritten.all_after('/* V3CACHE_BODY_BEGIN */')
	assert body.contains('consume(${beta_symbol});\nconsume(${alpha_symbol});')
	assert rewritten.count(alpha_definition) == 1
	assert rewritten.count(beta_definition) == 1
}

fn test_module_cache_string_symbol_rewrite_skips_c_string_contents() {
	old_value := 'before'
	new_value := 'after'
	old_symbol := module_cache_string_symbol(old_value)
	new_symbol := module_cache_string_symbol(new_value)
	unchanged_value := old_symbol
	unchanged_symbol := module_cache_string_symbol(unchanged_value)
	old_definition := 'static const string ${old_symbol} = {"${old_value}", ${old_value.len}, 1};'
	unchanged_definition := 'static const string ${unchanged_symbol} = {"${unchanged_value}", ${unchanged_value.len}, 1};'
	source := '${old_definition}\n${unchanged_definition}\n/* ${old_symbol} */\nint ${old_symbol}_suffix;\n/* V3CACHE_BODY_BEGIN */\nconsume(${old_symbol});\nconsume(${unchanged_symbol});\n'
	rewritten := modulecache.rewrite_cached_runtime_strings(source, [old_value, unchanged_value], [
		new_value,
		unchanged_value,
	]) or { panic('runtime string rewrite failed') }
	body := rewritten.all_after('/* V3CACHE_BODY_BEGIN */')
	assert body.contains('consume(${new_symbol});\nconsume(${unchanged_symbol});')
	assert rewritten.contains(unchanged_definition)
	assert rewritten.contains('/* ${old_symbol} */')
	assert rewritten.contains('int ${old_symbol}_suffix;')
}

fn test_module_cache_string_symbol_rewrite_rejects_partially_changed_duplicates() {
	x_symbol := module_cache_string_symbol('x')
	x_definition := 'static const string ${x_symbol} = {"x", 1, 1};'
	source := '${x_definition}\n/* V3CACHE_BODY_BEGIN */\nconsume(${x_symbol});\nconsume(${x_symbol});\n'
	if rewritten := modulecache.rewrite_cached_runtime_strings(source, ['x', 'x'], [
		'y',
		'x',
	])
	{
		assert false, rewritten
	}
}

fn test_cached_module_body_recreates_cross_module_generic_specializations() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_cross_module_generics_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'generic/generic.v', 'module generic

pub fn identity[T](value T) T {
	return value
}
')
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

import generic

pub fn value() int {
	return generic.identity[int](42)
}
')
	write_module_cache_file(root, 'outer/outer.v', 'module outer

import wrapper

pub fn value() int {
	return wrapper.value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import outer

fn main() {
	println(outer.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	wrapper_header_path := module_cache_artifact(cache_dir, 'wrapper_', '.vh')
	assert wrapper_header_path.len > 0
	assert !modulecache.header_needs_source(modulecache.Entry{
		header: wrapper_header_path
	})
	first_hashes := module_cache_object_hashes(cache_dir)

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_cached_generic_receiver_method_keeps_its_body() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_receiver_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'genericbox/genericbox.v', 'module genericbox

pub struct Box[T] {
pub:
	value T
}

pub fn (box Box[T]) get() T {
	return box.value
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import genericbox

fn main() {
	box := genericbox.Box[int]{
		value: 42
	}
	println(box.get())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	first_hashes := module_cache_object_hashes(cache_dir)
	header_path := module_cache_artifact(cache_dir, 'genericbox_', '.vh')
	assert header_path.len > 0
	assert !modulecache.header_needs_source(modulecache.Entry{
		header: header_path
	})
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('pub fn (box Box[T]) get() T {'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_cached_header_preserves_comptime_struct_fields() {
	mut a := flat.FlatAst.new()
	module_id := a.add_node(flat.Node{
		kind:  .module_decl
		value: 'config'
	})
	direct_field := a.add_node(flat.Node{
		kind:    .field_decl
		value:   'value'
		typ:     flat.source_type_int
		payload: flat.node_payload(['p'])
	})
	comptime_field := a.add_node(flat.Node{
		kind:    .field_decl
		value:   'enabled'
		typ:     flat.source_type_bool
		payload: flat.node_payload(['p'])
	})
	block_children := a.begin_children()
	a.add_child(comptime_field)
	comptime_block := a.add_node(flat.Node{
		kind:           .block
		children_start: block_children
		children_count: 1
	})
	struct_children := a.begin_children()
	a.add_child(direct_field)
	a.add_child(comptime_block)
	struct_id := a.add_node(flat.Node{
		kind:           .struct_decl
		value:          'Config'
		children_start: struct_children
		children_count: 2
	})
	file_children := a.begin_children()
	a.add_child(module_id)
	a.add_child(struct_id)
	a.add_node(flat.Node{
		kind:           .file
		value:          'config.v'
		children_start: file_children
		children_count: 2
	})
	tc := types.TypeChecker.new(a)
	header := modulecache.module_header(a, tc, 'config', '', map[string]string{})
	assert !header.contains('source bodies required')
	assert header.contains('\tvalue int')
	assert header.contains('\tenabled bool')
}

fn test_cached_struct_default_reads_typed_constant_storage() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_struct_default_index_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'defaulted/defaulted.v', 'module defaulted

const values = [41, 42]

@[params]
pub struct Config {
pub:
	first int = values[0]
}

pub fn cached_value() int {
	return Config{}.first
}

pub fn configured(config Config) int {
	return config.first
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import defaulted

fn main() {
	println(defaulted.Config{}.first)
	println(defaulted.cached_value())
	println(defaulted.configured())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41\n41\n41'
	header_path := module_cache_artifact(cache_dir, 'defaulted_', '.vh')
	assert header_path.len > 0
	assert !modulecache.header_needs_source(modulecache.Entry{
		header: header_path
	})
	header := os.read_file(header_path) or { panic(err) }
	assert header.count('pub struct Config {') == 1, header
	assert header.contains('@[params]\npub struct Config {'), header
	assert header.contains('values []int'), header
	assert !header.contains('values ='), header
	first_hashes := module_cache_object_hashes(cache_dir)

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '41\n41\n41'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_cached_scalar_const_keeps_stored_array_dependency() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_const_index_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'indexed/indexed.v', 'module indexed

pub const values = [41, 42]
pub const first = values[0]

pub fn cached_value() int {
	return first
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import indexed

fn main() {
	println(indexed.first)
	println(indexed.cached_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41\n41'
	header_path := module_cache_artifact(cache_dir, 'indexed_', '.vh')
	assert header_path.len > 0
	assert !modulecache.header_needs_source(modulecache.Entry{
		header: header_path
	})
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('pub const values []int'), header
	assert !header.contains('values ='), header
	assert header.contains('pub const first = values[0]'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '41\n41'
}

fn test_cached_global_with_unsupported_initializer_is_embedded() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_global_index_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'initialized/initialized.v', 'module initialized

const values = [41, 42]

__global first = values[0]

pub union Holder {
pub mut:
	value int
}

pub fn cached_value() int {
	return first
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import initialized

fn main() {
	println(initialized.cached_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'
	header_path := module_cache_artifact(cache_dir, 'initialized_', '.vh')
	assert header_path.len > 0
	assert !modulecache.header_needs_source(modulecache.Entry{
		header: header_path
	})
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('pub union Holder {'), header
	first_hashes := module_cache_object_hashes(cache_dir)

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '41'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn module_object_names(cache_dir string, module_name string) []string {
	mut names := []string{}
	for path in os.walk_ext(cache_dir, '.o') {
		name := os.file_name(path)
		if name.starts_with(module_name + '_') {
			names << name
		}
	}
	names.sort()
	return names
}

// The name of a module's object has the hash of its C. What else a program consists of must not
// show in that C: neither in the names of the functions that its closures become, nor in those of
// the panic frames that a program with `recover()` links in every `defer`.
fn test_the_c_of_a_module_does_not_depend_on_the_rest_of_the_program() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_stable_names_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'shared_part/shared_part.v', 'module shared_part

pub struct Log {
pub mut:
	lines []string
}

pub fn (mut l Log) add(text string) {
	l.lines << text
}

pub fn run(mut l Log, name string, times int) int {
	defer { l.add("done") }
	defer(fn) { l.add("left") }
	add := fn [name, mut l] (n int) int {
		inner := fn [n] (m int) int { return n * m }
		l.add(name)
		return inner(2)
	}
	mut sum := 0
	for i in 0 .. times {
		defer { l.add("round") }
		sum += add(i)
	}
	return sum
}

pub fn (l &Log) total(of fn (string) int) int {
	count := fn [of] (text string) int { return of(text) }
	mut sum := 0
	for line in l.lines {
		sum += count(line)
	}
	return sum
}
')
	write_module_cache_file(root, 'early_part/early_part.v', 'module early_part

pub fn run(name string) string {
	defer { eprint("") }
	first := fn [name] (s string) string { return name + s }
	second := fn [first] (s string) string { return first(s) + "!" }
	return second("?")
}
')
	body := '
	defer {
		if message := recover() { println(message) }
	}
	mut l := shared_part.Log{}
	println(shared_part.run(mut l, "x", 3))
	println(l.lines)
	println(l.total(fn (text string) int { return text.len }))
	panic("end")
}
'
	plain := os.join_path(root, 'plain.v')
	write_module_cache_file(root, 'plain.v', 'module main

import shared_part

fn main() {' + body)
	larger := os.join_path(root, 'larger.v')
	write_module_cache_file(root, 'larger.v', 'module main

import early_part
import shared_part

fn twice(f fn (int) int, x int) int {
	defer { eprint("") }
	return f(f(x))
}

fn main() {
	println(early_part.run("a"))
	println(twice(fn (x int) int { return x + 1 }, 3))' + body)
	mut objects := [][]string{}
	mut outputs := []string{}
	for source in [plain, larger] {
		name := os.file_name(source).all_before('.')
		cache_dir := os.join_path(root, 'cache_' + name)
		output := os.join_path(root, name)
		compile_module_cache_project(v3_bin, cache_dir, source, output)
		outputs << run_module_cache_binary(output)
		objects << module_object_names(cache_dir, 'shared_part')
	}
	assert outputs[1].all_after('5\n') == outputs[0], outputs.str()
	assert objects[0].len > 0
	assert objects[1] == objects[0]
}

// Other implementers of an interface can need another object of a module that uses it. A build
// knows those after its check, and starts over then, before it generates the C of the program.
fn test_builds_start_over_for_a_missing_object_before_they_generate_c() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_early_misses_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'checks/checks.v', 'module checks

pub fn positive(n int) !int {
	if n < 0 {
		return error("negative")
	}
	return n
}
')
	plain := 'module main

import checks

fn main() {
	println(checks.positive(1) or { panic(err) })
}
'
	with_error := 'module main

import checks

struct Refused {
	Error
}

fn refuse() ! {
	return Refused{}
}

fn main() {
	refuse() or { println(err is Refused) }
	println(checks.positive(2) or { panic(err) })
}
'
	early := 'no build with these C compilation flags and interface implementations'
	late := 'no object for these C compilation flags and interface implementations'
	mut outputs := []string{}
	for i, source in [plain, with_error, with_error.replace('positive(2)', 'positive(3)'),
		plain.replace('positive(1)', 'positive(4)')] {
		main_file := os.join_path(root, 'program_${i}', 'main.v')
		write_module_cache_file(root, 'program_${i}/main.v', source)
		write_module_cache_file(root, 'program_${i}/v.mod', "Module { name: 'program' }\n")
		output := os.join_path(root, 'output_${i}')
		built := os.exec(['env', 'V3CACHE=' + os.join_path(root, 'cache'), 'V3_CACHE_TRACE=1',
			v3_bin, '-cc', 'cc', '-path', '${root}|@vlib|@vmodules', '-o', output, main_file])
		assert built.exit_code == 0, built.output
		assert built.output.contains('module=checks reason=${early}') == (i == 1), '${i}: ${built.output}'
		assert !built.output.contains(late), '${i}: ${built.output}'
		outputs << run_module_cache_binary(output)
	}
	assert outputs == ['1', 'true\n2', 'true\n3', '4']
}

// The C flags of a program are in the order in which it imports its modules. That must not give
// its modules other objects.
fn test_the_order_of_imports_does_not_change_the_objects_of_modules() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_flag_order_${os.getpid()}')
	defer {
		os.rmdir_all(root) or {}
	}
	for name in ['first', 'second'] {
		write_module_cache_file(root, '${name}_headers/${name}.h', '#define ${name}_value VALUE_OF_${name}\n')
		write_module_cache_file(root, '${name}/${name}.c.v', 'module ${name}

#flag -I @DIR/../${name}_headers
#flag -D VALUE_OF_${name}=${name.len}

pub fn name() string {
	return "${name}"
}
')
	}
	write_module_cache_file(root, 'plain/plain.v', 'module plain

pub fn twice(n int) int {
	return n * 2
}
')
	mut outputs := []string{}
	mut objects := [][]string{}
	cache_dir := os.join_path(root, 'cache')
	for i, imports in [['first', 'second'], ['second', 'first']] {
		write_module_cache_file(root, 'main${i}.v', 'module main

import ${imports[0]}
import ${imports[1]}
import plain

fn main() {
	println(first.name() + second.name() + plain.twice(${i + 1}).str())
}
')
		output := os.join_path(root, 'output${i}')
		built := os.exec(['env', 'V3CACHE=' + cache_dir, 'V3_CACHE_TRACE=1', v3_bin, '-cc', 'cc',
			'-path', '${root}|@vlib|@vmodules', '-o', output, os.join_path(root, 'main${i}.v')])
		assert built.exit_code == 0, built.output
		assert i == 0 || !built.output.contains('object miss'), built.output
		outputs << run_module_cache_binary(output)
		objects << module_object_names(cache_dir, 'plain')
	}
	assert outputs == ['firstsecond2', 'firstsecond4']
	assert objects[0].len == 1
	assert objects[1] == objects[0]
}

fn test_cached_objects_of_conflicting_dependency_inputs_coexist() {
	root := os.join_path(os.temp_dir(), 'v3_module_cache_dependency_variants_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	old_cache := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', root, true)
	defer {
		if value := old_cache {
			os.setenv('V3CACHE', value, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'foo.v')
	write_module_cache_file(root, 'foo.v', 'module foo')
	write_module_cache_file(root, 'shared.h', '#define SHARED 1')
	write_module_cache_file(root, 'first.h', '#define FIRST 1')
	write_module_cache_file(root, 'second.h', '#define SECOND 1')
	shared := os.join_path(root, 'shared.h')
	first := {
		shared:                        modulecache.file_signature(shared)
		os.join_path(root, 'first.h'): modulecache.file_signature(os.join_path(root, 'first.h'))
	}
	second := {
		shared:                         modulecache.file_signature(shared)
		os.join_path(root, 'second.h'): modulecache.file_signature(os.join_path(root, 'second.h'))
	}
	manager := modulecache.new_manager(root, 'dependency-variants', true, '', '')
	assert manager.ensure_dir()
	compile_signature := 'flags'
	// Two programs generate the same C for the module, but include other native
	// headers. The second must not replace the object of the first one.
	first_entry := manager.object_publish_entry('foo', [source], compile_signature, first)
	// Both builds choose their paths while the cache is cold, before either
	// has published its object or stamp.
	second_entry := manager.object_publish_entry('foo', [source], compile_signature, second)
	assert second_entry.object != first_entry.object
	os.write_file(first_entry.object, 'first') or { panic(err) }
	manager.write_object_stamp(first_entry, 'foo', [source], first, compile_signature) or {
		panic(err)
	}
	os.write_file(second_entry.object, 'second') or { panic(err) }
	manager.write_object_stamp(second_entry, 'foo', [source], second, compile_signature) or {
		panic(err)
	}
	for _ in 0 .. 2 {
		found_first := manager.valid_object_for_compile_signature('foo', [source], compile_signature,
			first) or {
			assert false, 'the first program must keep its object'
			return
		}
		assert found_first.object == first_entry.object
		found_second := manager.valid_object_for_compile_signature('foo', [source],
			compile_signature, second) or {
			assert false, 'the second program must keep its object'
			return
		}
		assert found_second.object == second_entry.object
	}
	// A build that reuses an object records its inputs without narrowing the stamp.
	manager.write_reused_stamp('foo', [source], {
		shared: modulecache.file_signature(shared)
	}, compile_signature) or { panic(err) }
	_ := manager.valid_object_for_compile_signature('foo', [source], compile_signature, first) or {
		assert false, 'a reusing build must keep the stamp of the object it reused'
		return
	}
	// An edited dependency cannot overwrite the old object used by a running build.
	write_module_cache_file(root, 'first.h', '#define FIRST 2')
	edited := {
		shared:                        modulecache.file_signature(shared)
		os.join_path(root, 'first.h'): modulecache.file_signature(os.join_path(root, 'first.h'))
	}
	assert manager.object_publish_entry('foo', [source], compile_signature, edited).object != first_entry.object
}
