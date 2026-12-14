module driver

import os
import v.flat
import v.modulecache

fn test_cached_module_closure_dependencies_outlive_prepare_scope() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'closure': ['/vlib/builtin/closure/closure.v']
		}
		headers:        {
			'closure': 'module closure\nfn closure_data()\n'
		}
	}
	for i in 0 .. 64 {
		name := 'module_${i}'
		state.module_sources[name] = ['/vlib/${name}/module.v']
		state.headers[name] = 'module ${name}\nfn value()\n'
	}
	scope := prealloc_scope_begin_for_v3()
	mut bodies := map[string]string{}
	for i in 0 .. 64 {
		bodies['module_${i}'] = if i % 2 == 0 {
			'void value() { closure__closure_data(); }'
		} else {
			'void value() { kept_wrapper(); }'
		}
	}
	prefix := '${v3_program_wrappers_begin}\nstatic void kept_wrapper(void) { closure__closure_data(); }\n${v3_program_wrappers_end}\n'
	cache_record_closure_dependencies(bodies, prefix, scope, mut state)
	$if prealloc {
		for i in 0 .. 64 {
			name := 'module_${i}'
			header := state.headers[name]
			dependencies := state.module_dependencies[name]
			assert !unsafe { prealloc_scope_owns(scope, header.str) }, name
			assert !unsafe { prealloc_scope_owns(scope, dependencies.data) }, name
		}
	}
	prealloc_scope_leave_for_v3(scope)
	prealloc_scope_free_for_v3(scope)
	// The preparation arena has gone away, including temporary module names and
	// the storage that growing dependency maps and arrays would allocate there.
	for i in 0 .. 64 {
		name := 'module_${i}'
		assert state.headers[name].contains('import builtin.closure as ${closure_runtime_import_alias}')
		assert state.module_dependencies[name] == ['closure']
	}
}

@[unsafe]
fn test_cached_module_preserves_generated_closure_dependencies() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'os':      ['/vlib/os/os.v']
			'closure': ['/vlib/builtin/closure/closure.v']
			'other':   ['/vlib/other/other.v']
		}
		headers:        {
			'os':      'module os\nfn execvp()\n'
			'closure': 'module closure\nfn closure_try_destroy()\n'
			'other':   'module other\nfn unrelated()\n'
		}
	}
	cache_record_closure_dependencies({
		'os':      'void os__execvp() { closure__closure_try_destroy(value); }'
		'closure': 'void closure__closure_try_destroy() {}'
		'other':   'void other__unrelated() { puts("closure__fake"); /* closure__unused */ }'
	}, '', unsafe { nil }, mut state)
	assert state.headers['os'].contains('import builtin.closure as ${closure_runtime_import_alias}')
	assert cache_dependency_modules(&state, ['os']) == ['closure']
	assert !state.headers['closure'].contains('import builtin.closure')
	assert !state.headers['other'].contains('import builtin.closure')
	first_header := state.headers['os']
	cache_record_closure_dependencies({
		'os': 'void os__execvp() { closure__closure_try_destroy(value); }'
	}, '', unsafe { nil }, mut state)
	assert state.headers['os'] == first_header
	cache_record_closure_dependencies({
		'other': 'void other__use() { kept_wrapper(); }'
	}, '${v3_program_wrappers_begin}\nstatic void kept_wrapper(void) { closure__closure_data(); }\nstatic void unused_wrapper(void) { missing(); }\n${v3_program_wrappers_end}\n', unsafe { nil }, mut state)
	assert cache_dependency_modules(&state, ['other']) == ['closure']
}

fn test_cached_module_wrappers_without_closure_references_add_no_dependency() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'closure': ['/vlib/builtin/closure/closure.v']
			'plain':   ['/vlib/plain/plain.v']
		}
		headers:        {
			'closure': 'module closure\nfn closure_data()\n'
			'plain':   'module plain\nfn use()\n'
		}
	}
	cache_record_closure_dependencies({
		'plain': 'void plain__use() { plain_wrapper(); }'
	}, 'void closure__closure_data(void);\n${v3_program_wrappers_begin}\nstatic void plain_wrapper(void) { missing(); }\n${v3_program_wrappers_end}\n',
		unsafe { nil }, mut state)
	assert !state.headers['plain'].contains('import builtin.closure')
	assert cache_dependency_modules(&state, ['plain']).len == 0
}

fn test_cached_closure_dependencies_use_the_resolved_runtime_identity() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'builtin.closure': ['/vlib/builtin/closure/closure.v']
			'closure':         ['/project/closure/closure.v']
		}
		headers:        {
			'builtin.closure': 'module closure\nfn closure_data()\n'
			'closure':         'module closure\nfn sample()\n'
		}
	}
	for name in ['direct', 'wrapped', 'user_body', 'user_wrapper', 'quoted'] {
		state.module_sources[name] = ['/project/${name}/module.v']
		state.headers[name] = 'module ${name}\nfn value()\n'
	}
	prefix := '${v3_program_wrappers_begin}
static void runtime_wrapper(void) { builtin__closure__closure_data(); }
static void user_wrapper(void) { closure__sample(); }
${v3_program_wrappers_end}\n'
	cache_record_closure_dependencies({
		'direct':          'void direct__value() { builtin__closure__closure_data(); }'
		'wrapped':         'void wrapped__value() { runtime_wrapper(); }'
		'user_body':       'void user_body__value() { closure__sample(); }'
		'user_wrapper':    'void user_wrapper__value() { user_wrapper(); }'
		'quoted':          'void quoted__value() { puts("builtin__closure__fake"); /* builtin__closure__unused */ }'
		'builtin.closure': 'void builtin__closure__closure_data() {}'
	}, prefix, unsafe { nil }, mut state)
	for name in ['direct', 'wrapped'] {
		assert state.module_dependencies[name] == ['builtin.closure']
		assert cache_dependency_modules(&state, [name]) == ['builtin.closure']
		assert state.headers[name].contains('import builtin.closure as ${closure_runtime_import_alias}')
	}
	for name in ['closure', 'user_body', 'user_wrapper', 'quoted', 'builtin.closure'] {
		assert name !in state.module_dependencies
		assert !state.headers[name].contains('import builtin.closure')
	}
}

@[unsafe]
fn test_cached_modules_keep_their_own_wrapper_closure_dependencies() {
	mut state := V3ModuleCacheState{
		module_sources: {
			'closure': ['/vlib/builtin/closure/closure.v']
		}
		headers:        {
			'closure': 'module closure\nfn closure_data()\n'
		}
	}
	for name in ['first', 'second', 'unrelated'] {
		state.module_sources[name] = ['/vlib/${name}/module.v']
		state.headers[name] = 'module ${name}\nfn value()\n'
	}
	prefix := '${v3_program_wrappers_begin}
static void closure_wrapper(void) { closure__closure_data(); }
static void outer_wrapper(void) { closure_wrapper(); }
static void plain_wrapper(void) { puts("closure__not_a_call"); }
${v3_program_wrappers_end}\n'
	cache_record_closure_dependencies({
		'first':     'void first__value() { outer_wrapper(); }'
		'second':    'void second__value() { closure_wrapper(); }'
		'unrelated': 'void unrelated__value() { plain_wrapper(); }'
	}, prefix, unsafe { nil }, mut state)
	for name in ['first', 'second'] {
		assert state.module_dependencies[name] == ['closure']
		assert state.headers[name].contains('import builtin.closure as ${closure_runtime_import_alias}')
	}
	assert 'unrelated' !in state.module_dependencies
	assert !state.headers['unrelated'].contains('import builtin.closure')
}

fn test_module_cache_compiler_identity_changes_when_executable_changes() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_vexe_identity_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	vexe := os.join_path(root, 'v')
	os.write_file(vexe, 'old compiler')!
	old_identity := v3_cache_compiler_executable_identity(vexe)
	os.write_file(vexe, 'new compiler executable')!
	new_identity := v3_cache_compiler_executable_identity(vexe)
	assert old_identity != new_identity
}

// Without usable file metadata the compiler identity must fall back to the
// executable contents.
fn test_module_cache_compiler_identity_changes_without_file_metadata() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_vexe_no_metadata_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	name := 'V3_TEST_NO_FILE_METADATA'
	was_set := name in os.environ()
	old_value := os.getenv(name)
	defer {
		if was_set {
			os.setenv(name, old_value, true)
		} else {
			os.unsetenv(name)
		}
		os.rmdir_all(root) or {}
	}
	vexe := os.join_path(root, 'v')
	os.write_file(vexe, 'old compiler')!
	os.setenv(name, vexe, true)
	old_identity := v3_cache_compiler_executable_identity(vexe)
	// Same size, different bytes.
	os.write_file(vexe, 'new compiler')!
	new_identity := v3_cache_compiler_executable_identity(vexe)
	assert old_identity != new_identity
}

// A development compiler reads its embedded C headers at run time, so editing one
// must change the cache identity without a rebuild.
fn test_module_cache_compiler_runtime_inputs_identity_changes_when_a_header_changes() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_runtime_inputs_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	for name in v3_cache_compiler_runtime_inputs {
		path := os.join_path(root, name)
		os.mkdir_all(os.dir(path))!
		os.write_file(path, 'old header')!
		// Keep a coarse file system clock from giving the rewrite the same time stamp.
		os.utime(path, 1_000_000_000, 1_000_000_000)!
	}
	for name in v3_cache_compiler_runtime_inputs {
		old_identity := v3_cache_compiler_runtime_inputs_identity(root)
		// Same size, different bytes.
		os.write_file(os.join_path(root, name), 'new header')!
		new_identity := v3_cache_compiler_runtime_inputs_identity(root)
		assert old_identity != new_identity, name
	}
}

// Every `$embed_file` of the compiler is read at run time by a development build,
// so it must be part of the cache identity.
fn test_module_cache_compiler_runtime_inputs_cover_compiler_embedded_files() {
	vroot := os.real_path(@VMODROOT)
	vlib_v := os.join_path(vroot, 'vlib', 'v')
	mut embedded := map[string]bool{}
	for file in os.walk_ext(vlib_v, '.v') {
		normalized := file.replace('\\', '/')
		if file.ends_with('_test.v') || normalized.contains('/tests/')
			|| normalized.contains('/testdata/') {
			continue
		}
		for line in os.read_lines(file)! {
			code := line.all_before('//')
			if !code.contains('\$embed_file(') {
				continue
			}
			argument := code.all_after('\$embed_file(').trim_space()
			assert argument.len > 1, '${file}: ${line}'
			name := argument[1..].all_before(argument[0..1])
			target := if name.starts_with('@VEXEROOT/') {
				os.real_path(os.join_path(vroot, name.all_after('@VEXEROOT/')))
			} else {
				os.real_path(os.join_path(os.dir(file), name))
			}
			relative := os.path_rel(vroot, target)!.replace('\\', '/')
			assert relative in v3_cache_compiler_runtime_inputs, '${file}: ${line}'
			embedded[relative] = true
		}
	}
	assert embedded.len == v3_cache_compiler_runtime_inputs.len
}

fn test_large_cold_cache_restarts_without_cache() {
	limit := scoped_large_cold_cache_node_limit
	assert should_restart_v3_large_cold_cache(true, true, limit, false, false, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit - 1, false, false, false)
	assert !should_restart_v3_large_cold_cache(false, true, limit, false, false, false)
	assert should_restart_v3_large_cold_cache(true, false, limit, false, false, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit, true, false, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit, false, true, false)
	assert !should_restart_v3_large_cold_cache(true, true, limit, false, false, true)
}

fn test_large_cold_cache_marker_bypasses_unchanged_sources_and_invalidates_changes() {
	root := os.join_path(os.vtmp_dir(), 'v3_large_cold_cache_marker_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, 'fn main() {}\n')!
	marker_path := v3_large_cold_cache_marker_path(os.join_path(root, 'cache'), source_path, [])
	assert write_v3_large_cold_cache_marker(marker_path, [source_path])
	assert valid_v3_large_cold_cache_marker(marker_path)

	os.write_file(os.join_path(root, 'added.v'), 'fn added() {}\n')!
	assert !valid_v3_large_cold_cache_marker(marker_path)
	assert !os.exists(marker_path)

	assert write_v3_large_cold_cache_marker(marker_path, [source_path])
	assert valid_v3_large_cold_cache_marker(marker_path)
	os.write_file(source_path, 'fn main() { println(1) }\n')!
	assert !valid_v3_large_cold_cache_marker(marker_path)
}

fn test_large_cold_cache_marker_is_scoped_to_the_input_set() {
	cache_dir := os.join_path(os.vtmp_dir(), 'v3_large_cold_cache_marker_paths')
	first := v3_large_cold_cache_marker_path(cache_dir, '/project/main.v', [])
	second := v3_large_cold_cache_marker_path(cache_dir, '/project/other.v', [])
	with_list := v3_large_cold_cache_marker_path(cache_dir, '/project/main.v', [
		'/project/extra.v',
	])
	assert first != second
	assert first != with_list
}

fn test_large_cold_cache_marker_keeps_content_signatures_as_metadata_ages() {
	root := os.join_path(os.vtmp_dir(), 'v3_large_cold_cache_no_metadata_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	name := 'V3_TEST_NO_FILE_METADATA'
	previous := os.getenv_opt(name)
	defer {
		if value := previous {
			os.setenv(name, value, true)
		} else {
			os.unsetenv(name)
		}
	}
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, 'fn main() { println(1) }\n')!
	os.utime(source_path, 1_650_000_000, 1_650_000_000)!
	marker_path := v3_large_cold_cache_marker_path(os.join_path(root, 'cache'), source_path, [])

	os.setenv(name, source_path, true)
	assert write_v3_large_cold_cache_marker(marker_path, [source_path])
	assert valid_v3_large_cold_cache_marker(marker_path)
	os.unsetenv(name)
	assert valid_v3_large_cold_cache_marker(marker_path)

	os.write_file(source_path, 'fn main() { println(2) }\n')!
	os.utime(source_path, 1_650_000_000, 1_650_000_000)!
	assert !valid_v3_large_cold_cache_marker(marker_path)
	assert !os.exists(marker_path)
}

fn test_whole_program_cache_is_not_persistent_for_test_inputs() {
	old_v3cache := os.getenv('V3CACHE')
	had_v3cache := 'V3CACHE' in os.environ()
	defer {
		if had_v3cache {
			os.setenv('V3CACHE', old_v3cache, true)
		} else {
			os.unsetenv('V3CACHE')
		}
	}
	os.unsetenv('V3CACHE')
	assert persistent_program_cache_enabled(true, false, os.join_path(os.temp_dir(), 'v3_cache'))
	assert !persistent_program_cache_enabled(true, true, os.join_path(os.temp_dir(), 'v3_cache'))
	assert !persistent_program_cache_enabled(false, false, os.join_path(os.temp_dir(), 'v3_cache'))
	assert !persistent_program_cache_enabled(true, false, os.join_path(os.temp_dir(),
		'tsession_test'))
	os.setenv('V3CACHE', os.join_path(os.temp_dir(), 'bounded_v3_cache'), true)
	assert persistent_program_cache_enabled(true, false, os.join_path(os.temp_dir(),
		'tsession_test'))
}

fn test_builtin_bundle_module_inputs_do_not_reuse_the_bundle_object() {
	assert input_owns_builtin_bundle_module(os.join_path(@VEXEROOT, 'vlib', 'math', 'bits',
		'bits_test.v'), @VEXEROOT)
	assert input_owns_builtin_bundle_module(os.join_path(@VEXEROOT, 'vlib', 'strings'), @VEXEROOT)
	assert !input_owns_builtin_bundle_module(os.join_path(@VEXEROOT, 'vlib', 'math', 'math_test.v'),
		@VEXEROOT)
}

// compiler_modules_that_import returns the modules of the compiler that import the module
// `name`, directly or not, and `name`.
fn compiler_modules_that_import(name string) []string {
	vlib := os.join_path(@VEXEROOT, 'vlib')
	mut imports := map[string][]string{}
	for path in os.walk_ext(os.join_path(vlib, 'v'), '.v') {
		file := path.replace('\\', '/')
		if file.ends_with('_test.v') || file.ends_with('_test.c.v') || file.contains('/tests/')
			|| file.contains('/testdata/') || file.contains('_tests/') {
			continue
		}
		dir := os.dir(file).all_after_last('/vlib/').replace('/', '.')
		for line in os.read_lines(path) or { [] } {
			if line.starts_with('import v.') {
				imports[dir] << line['import '.len..].all_before(' ').all_before('{')
			}
		}
	}
	mut reached := {
		name: true
	}
	for {
		before := reached.len
		for dir, names in imports {
			if names.any(it in reached) {
				reached[dir] = true
			}
		}
		if reached.len == before {
			break
		}
	}
	// The directory of `v.v`, which is the main module of the compiler.
	reached.delete('v')
	mut modules := reached.keys()
	modules.sort()
	return modules
}

fn test_compiler_pool_modules_are_those_that_import_the_workers() {
	assert compiler_modules_that_import('v.workers') == compiler_pool_modules
}

fn test_inputs_that_use_the_compiler_pool() {
	vlib := os.join_path(@VEXEROOT, 'vlib')
	assert inputs_use_compiler_pool([os.join_path(vlib, 'v', 'v.v')])
	assert inputs_use_compiler_pool([os.join_path(vlib, 'v', 'types', 'checker.v')])
	assert inputs_use_compiler_pool([os.join_path(@VEXEROOT, 'cmd', 'tools', 'vverify', 'vverify.v')])
	assert !inputs_use_compiler_pool([os.join_path(vlib, 'v', 'token', 'token.v')])
	assert !inputs_use_compiler_pool([os.join_path(vlib, 'strings', 'builder_test.v')])
	root := os.join_path(os.vtmp_dir(), 'compiler_pool_inputs_${os.getpid()}')
	dir := os.join_path(root, 'cmd', 'tools')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	sources := {
		'none.v':       'import os\n\nfn main() {}\n'
		'parser.v':     'module main\n\nimport os\nimport v.parser { Parser }\n\nfn main() {}\n'
		'alias.v':      'import v.gen.c as cgen\n\nfn main() {}\n'
		'prefix.v':     'import v.parserx\nimport v.token\n\nfn main() {}\n'
		'text.v':       "fn main() {\n\tprintln('\nimport v.parser\n')\n}\n"
		'other_test.v': 'module types\n\nfn test_a() {}\n'
	}
	for name, source in sources {
		os.write_file(os.join_path(dir, name), source)!
		assert inputs_use_compiler_pool([os.join_path(dir, name)]) == (name in [
			'parser.v',
			'alias.v',
		]), name
	}
	assert inputs_use_compiler_pool([os.join_path(dir, 'none.v'), os.join_path(dir, 'alias.v')])
	outside := os.join_path(root, 'parser.v')
	os.write_file(outside, sources['parser.v'])!
	assert !inputs_use_compiler_pool([outside])
}

const test_wrapper_sections = "/* V3CACHE_PROGRAM_WRAPPERS */
i64 Worker__value(main__Worker);
typedef struct { main__Worker receiver; } _mvctx_1;
static i64 _mvwrap_1(void) { _mvctx_1* ctx = (_mvctx_1*)closure_data(); return Worker__value(ctx->receiver); }
static void* work_args_thread_wrapper(void* arg) { return work_thread_body(arg); }
static void* work_thread_body(void* arg) { work(arg); return 0; }
/* V3CACHE_PROGRAM_WRAPPERS_END */

/* V3CACHE_PROGRAM_WRAPPERS */
static void gc_abort_callback_adapter_7(const char* arg0) { gc_abort((char*)arg0); }
static void drop_context_3(void* data) { context* ctx = (context*)data;
	string__free(&ctx->name); char brace = '}';
}
typedef void (*__v3_callback_identity_fn)(void);
static __v3_callback_identity_fn __v3_callback_identity(__v3_callback_identity_fn __v3_identity_candidate) {
	if (__v3_identity_candidate == (__v3_callback_identity_fn)gc_abort_callback_adapter_7) { return (__v3_callback_identity_fn)gc_abort; }
	if (__v3_identity_candidate == (__v3_callback_identity_fn)other_callback_adapter_9) { return (__v3_callback_identity_fn)main__other; }
	return __v3_identity_candidate;
}
static void other_callback_adapter_9(int arg0) { main__other(arg0); }
/* V3CACHE_PROGRAM_WRAPPERS_END */
"

fn test_module_object_keeps_only_the_wrappers_its_code_refers_to() {
	declarations := 'typedef struct string string;\n${test_wrapper_sections}int after;\n'
	// The code of `builtin` passes its own callback adapter and compares callbacks.
	builtin_body := 'void init(void) { GC_set_abort_func(gc_abort_callback_adapter_7); bool same = __v3_callback_identity(a) == __v3_callback_identity(b); }\n'
	pruned := prune_foreign_program_wrappers(declarations, builtin_body)
	assert pruned.contains('static void gc_abort_callback_adapter_7('), pruned
	// The wrappers of the program refer to its functions: an object that carried
	// them would not link into another program.
	assert !pruned.contains('_mvwrap_1'), pruned
	assert !pruned.contains('work_args_thread_wrapper'), pruned
	assert !pruned.contains('work_thread_body'), pruned
	assert !pruned.contains('drop_context_3'), pruned
	assert !pruned.contains('string__free(&ctx->name)'), pruned
	assert !pruned.contains('other_callback_adapter_9'), pruned
	assert !pruned.contains('main__other'), pruned
	// The identity function stays, and knows the wrapper that stays.
	assert pruned.contains('(__v3_callback_identity_fn)gc_abort_callback_adapter_7) { return'), pruned
	assert pruned.contains('\treturn __v3_identity_candidate;\n}\n'), pruned
	// Declarations emit nothing, and what surrounds the sections is untouched.
	assert pruned.contains('i64 Worker__value(main__Worker);'), pruned
	assert pruned.contains('typedef struct { main__Worker receiver; } _mvctx_1;'), pruned
	assert pruned.starts_with('typedef struct string string;\n'), pruned
	assert pruned.ends_with('int after;\n'), pruned

	// A wrapper that a kept wrapper calls is kept with it.
	spawning_body := 'void start(void) { pthread_create(&t, 0, work_args_thread_wrapper, args); }\n'
	spawning := prune_foreign_program_wrappers(declarations, spawning_body)
	assert spawning.contains('static void* work_args_thread_wrapper('), spawning
	assert spawning.contains('static void* work_thread_body('), spawning
	assert !spawning.contains('_mvwrap_1'), spawning
	assert !spawning.contains('__v3_callback_identity(__v3_callback_identity_fn __v3_identity_candidate) {'), spawning

	// Code that refers to every wrapper gets the declarations as they are.
	everything := 'gc_abort_callback_adapter_7 _mvwrap_1 work_args_thread_wrapper drop_context_3 other_callback_adapter_9 __v3_callback_identity'
	assert prune_foreign_program_wrappers(declarations, everything) == declarations
	assert prune_foreign_program_wrappers('int plain;\n', builtin_body) == 'int plain;\n'
}

// What stays in a wrapper section whatever the code of the object refers to can
// refer to a `static` wrapper itself. Taking that wrapper out would leave C that
// names a function which is not there.
fn test_module_object_keeps_the_wrappers_that_retained_items_refer_to() {
	section := '/* V3CACHE_PROGRAM_WRAPPERS */
static void adapter(void) { adapter_helper(); }
static void adapter_helper(void) { main__work(); }
static void (*handler)(void) = adapter;
static void lonely_adapter(void) { main__other(); }
int IShape__area(IShape* i);
int IShape__area(IShape* i) {
	return shape_area_adapter(i);
}
static int shape_area_adapter(IShape* i) { return 4; }
static void drop_tree(main__Tree* _value);
static void drop_tree(main__Tree* _value) { drop_tree(_value->next); }
static void drop_list(main__List* _value);
static void drop_list(main__List* _value) { main__free(_value); }
/* V3CACHE_PROGRAM_WRAPPERS_END */
'
	declarations := 'int before;\n${section}int after;\n'
	// The code of the module refers to one of the two cleanup helpers and to no
	// other wrapper.
	pruned := prune_foreign_program_wrappers(declarations, 'void clear(main__List* l) { drop_list(l); }\n')
	// The initialized variable stays, so the wrapper it holds does, and so does
	// the one that this wrapper calls.
	assert pruned.contains('static void (*handler)(void) = adapter;'), pruned
	assert pruned.contains('static void adapter(void) { adapter_helper(); }'), pruned
	assert pruned.contains('static void adapter_helper(void) { main__work(); }'), pruned
	// A function that is not `static` stays, with the wrapper it calls.
	assert pruned.contains('int IShape__area(IShape* i) {\n\treturn shape_area_adapter(i);\n}'), pruned
	assert pruned.contains('static int shape_area_adapter(IShape* i) { return 4; }'), pruned
	// Nothing refers to these, and a function goes with the declaration that
	// precedes its definition.
	assert !pruned.contains('lonely_adapter'), pruned
	assert !pruned.contains('drop_tree'), pruned
	assert pruned.contains('static void drop_list(main__List* _value);'), pruned
	assert pruned.contains('static void drop_list(main__List* _value) { main__free(_value); }'), pruned
	assert pruned.starts_with('int before;\n') && pruned.ends_with('int after;\n'), pruned
	// The retained items are what keeps the objects of this program to itself.
	opaque := v3_opaque_program_wrappers(declarations)
	assert opaque.contains('static void (*handler)(void) = adapter;'), opaque
	assert opaque.contains('int IShape__area(IShape* i) {'), opaque
	assert !opaque.contains('adapter_helper'), opaque
	// A variable whose initializer ends like a prototype is no declaration.
	item := v3_program_wrapper_item('static void (*handler)(void) = (adapter);', 0, 1)
	assert !item.declares && item.function == ''
	assert v3_static_prototype_name(item) == ''
	assert v3_static_prototype_name(v3_program_wrapper_item('static void drop_tree(main__Tree* _value);',
		0, 1)) == 'drop_tree'
	assert v3_static_prototype_name(v3_program_wrapper_item('i64 Worker__value(main__Worker);',
		0, 1)) == ''
}

fn test_cached_object_signature_ignores_prunable_program_wrappers() {
	// A build that parses a module from its header generates none of that module's
	// wrappers, and has to find the object that the build from source published.
	base := 'base signature'
	plain := v3_cached_object_program_compile_signature(base, '')
	from_source := '#define V3CACHE_PROGRAM_UNIT 1\n${test_wrapper_sections}/* V3CACHE_BODY_BEGIN */\n'
	from_header := '#define V3CACHE_PROGRAM_UNIT 1\n/* V3CACHE_BODY_BEGIN */\n'
	assert v3_opaque_program_wrappers(from_source) == ''
	assert v3_cached_object_program_compile_signature(base, from_source) == plain
	assert v3_cached_object_program_compile_signature(base, from_header) == plain
}

fn test_cached_object_signature_keeps_unprunable_program_wrappers_apart() {
	// What a wrapper section holds besides functions and declarations stays in
	// every module object of the build, so those objects serve that program only.
	base := 'base signature'
	plain := v3_cached_object_program_compile_signature(base, '')
	stateful := '/* V3CACHE_PROGRAM_WRAPPERS */\nstatic int wrapper_calls = 0;\nstatic void counted(void) { wrapper_calls++; }\n/* V3CACHE_PROGRAM_WRAPPERS_END */\n'
	assert v3_opaque_program_wrappers(stateful) == 'static int wrapper_calls = 0;\n'
	first := v3_cached_object_program_compile_signature(base, stateful)
	assert first != plain
	other := v3_cached_object_program_compile_signature(base, stateful.replace('wrapper_calls = 0', 'wrapper_calls = 1'))
	assert other != plain && other != first
	exported := '/* V3CACHE_PROGRAM_WRAPPERS */\nint IShape__area(IShape* i) {\n\treturn 0;\n}\n/* V3CACHE_PROGRAM_WRAPPERS_END */\n'
	assert v3_cached_object_program_compile_signature(base, exported) != plain
	unfinished := '/* V3CACHE_PROGRAM_WRAPPERS */\nstatic void broken(void) {\n\tint x;\n'
	assert v3_cached_object_program_compile_signature(base, unfinished) != plain
}

fn test_cached_object_signature_covers_the_arguments_of_the_object_compiler() {
	// The system `cc` gets none, and its objects keep the key they had.
	plain := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '', '',
		'-w', []string{}, false, '')
	assert !plain.contains('compiler_args=')
	// TinyCC is given its resource directory and the include root of the SDK: an
	// object compiled against another SDK is another object.
	first_sdk := v3_cached_object_compile_signature(V3CachedObjectCompiler{
		path: 'tcc'
		args: ['-B/v/thirdparty/tcc/lib', '-I/sdk/26.0/usr/include']
	}, 'c11', '', '', '-w', []string{}, false, '')
	second_sdk := v3_cached_object_compile_signature(V3CachedObjectCompiler{
		path: 'tcc'
		args: ['-B/v/thirdparty/tcc/lib', '-I/sdk/26.5/usr/include']
	}, 'c11', '', '', '-w', []string{}, false, '')
	assert first_sdk != plain
	assert first_sdk != second_sdk
}

fn test_cached_object_signature_keeps_panic_frame_objects_apart() {
	base := 'base signature'
	plain := 'int declaration;\n/* V3CACHE_BODY_BEGIN */\n'
	with_frames := 'typedef struct v_unwind_frame {\n\tstruct v_unwind_frame* prev;\n} v_unwind_frame;\n/* V3CACHE_BODY_BEGIN */\n'
	no_frames := v3_cached_object_program_compile_signature(base, '')
	assert v3_cached_object_program_compile_signature(base, plain) == no_frames
	assert v3_cached_object_program_compile_signature(base, with_frames) != no_frames
	after_include := '#include <setjmp.h>\n${with_frames}'
	assert v3_cached_object_program_compile_signature(base, after_include) != no_frames
}

fn test_cached_object_signature_ignores_panic_frame_text_in_string_literals() {
	// A program that compiles the C generator holds its source text as literals.
	// A build that reads that module from its header has no such literals, so the
	// literals must not give the objects of the cold build a different signature.
	base := 'base signature'
	literal := 'static const char _str_7[] = "typedef struct v_unwind_frame {";\n\tputs("typedef struct v_unwind_frame {");\n/* V3CACHE_BODY_BEGIN */\n'
	assert v3_cached_object_program_compile_signature(base, literal) == v3_cached_object_program_compile_signature(base,
		'')
}

fn test_cached_object_signature_keeps_system_libc_header_layouts_apart() {
	base := 'base signature'
	headerless := v3_cached_object_program_compile_signature(base, 'int declaration;\n')
	native := v3_cached_object_program_compile_signature(base, '// preamble\n#define V_MANUAL_STDLIB_HEADERS 1\nint declaration;\n')
	assert headerless == '${base}\nsystem_libc_headers=false'
	assert native == '${base}\nsystem_libc_headers=true'
	assert v3_cached_object_program_compile_signature(base, 'const char *text = "#define V_MANUAL_STDLIB_HEADERS 1";\n') == headerless
}

fn test_cache_function_reference_counts_scans_source_once() {
	candidates := {
		'alpha__one': true
		'beta__two':  true
	}
	counts := cache_function_reference_counts('void alpha__one(void); alpha__one(); beta__two(); beta__two_extra(); alpha__one();',
		candidates)
	assert counts['alpha__one'] == 2
	assert counts['beta__two'] == 1
}

fn test_c_source_references_identifiers_ignores_comments_strings_and_longer_names() {
	identifiers := {
		'local_helper': true
	}
	assert c_source_references_identifiers('int call(void) { return local_helper(); }', identifiers)
	assert c_source_references_identifiers('#define CALL_LOCAL() local_helper()\n', identifiers)
	assert !c_source_references_identifiers('// local_helper()\n/* local_helper */\nconst char *name = "local_helper";\nint local_helper_extra(void);\n',
		identifiers)
}

fn test_target_libc_cached_prefix_refreshes_when_thread_support_changes() {
	no_threads := '#include <stdint.h>\n'
	type_only := '#include <pthread.h>\ntypedef struct { pthread_t handle; } __v_thread;\n'
	runtime := '${type_only}static __v_thread __v_thread_spawn(void);\n'
	pthread_header := '#include <pthread.h>\n'
	assert target_libc_cached_prefix_needs_thread_refresh(no_threads,
		'void main__main(void) { pthread_self(); }')
	assert !target_libc_cached_prefix_needs_thread_refresh(pthread_header,
		'void main__main(void) { pthread_self(); }')
	assert target_libc_cached_prefix_needs_thread_refresh(no_threads,
		'void main__main(void) { sizeof(__v_thread); }')
	assert !target_libc_cached_prefix_needs_thread_refresh(type_only,
		'void main__main(void) { sizeof(__v_thread); }')
	assert target_libc_cached_prefix_needs_thread_refresh(type_only,
		'void main__main(void) { __v_thread_spawn(); }')
	assert !target_libc_cached_prefix_needs_thread_refresh(runtime,
		'void main__main(void) { __v_thread_spawn(); }')
	assert target_libc_cached_prefix_needs_thread_refresh(runtime,
		'void main__main(void) { sizeof(__v_thread); }')
	assert target_libc_cached_prefix_needs_thread_refresh(runtime, 'void main__main(void) {}')
	assert target_libc_cached_prefix_needs_thread_refresh(type_only, 'void main__main(void) {}')
	assert !target_libc_cached_prefix_needs_thread_refresh(no_threads,
		'// __v_thread pthread_self\nconst char *name = "__v_thread_spawn pthread_create";\n')
}

fn test_cached_native_owner_restores_stripped_implementation_context() {
	path := os.real_path('/tmp/sokol_gl.h')
	include_line := '#include "${c_include_path(path)}"'
	state := &V3ModuleCacheState{
		module_sources:        {
			'sgl': ['/tmp/sgl.v']
		}
		module_native_roots:   {
			'sgl': [path]
		}
		native_root_contexts:  {
			path: ['#define SOKOL_IMPL']
		}
		native_root_owners:    {
			path: 'sgl'
		}
		native_source_modules: {
			'sgl': true
		}
	}
	native := cache_source_with_cached_native_inputs('/* v3 cache omitted SOKOL_IMPL */\n${include_line}\n',
		state, ['sgl'])
	define_pos := native.source.index('#define SOKOL_IMPL') or { -1 }
	include_pos := native.source.index(include_line) or { -1 }
	assert native.has_native
	assert define_pos >= 0
	assert include_pos > define_pos
}

fn test_cache_probe_language_unions_input_and_flag_languages() {
	assert cache_probe_language('c', []string{}) == 'c'
	assert cache_probe_language('objective-c', []string{}) == 'objective-c'
	assert cache_probe_language('c++', []string{}) == 'c++'
	assert cache_probe_language('objective-c++', []string{}) == 'objective-c++'
	// A C++ input plus a command-line Objective-C request needs both macros.
	assert cache_probe_language('c++', ['-fobjc-arc']) == 'objective-c++'
	assert cache_probe_language('c', ['-x', 'objective-c']) == 'objective-c'
}

fn test_c_source_file_scope_identifiers_excludes_function_bodies_and_directives() {
	identifiers := c_source_file_scope_identifiers('#define SYSTEM_HELPER() ignored_helper()
#define LOCAL_FN(name) static int name(void)
LOCAL_FN(macro_helper) {
	return system_helper();
}
static int local_state;
')
	assert identifiers['LOCAL_FN']
	assert identifiers['macro_helper']
	assert identifiers['local_state']
	assert !identifiers['ignored_helper']
	assert !identifiers['system_helper']
}

fn test_v_c_identifiers_accepts_spaced_and_commented_selectors() {
	assert v_c_identifiers('C /* selector */ . helper()\nC\n.\nother()\nC // line comment\n. line_helper()') == [
		'helper',
		'other',
		'line_helper',
	]
	assert v_c_identifiers('// C.fake()\nC.real_value') == [
		'real_value',
	]
}

fn test_prune_cached_native_function_prototypes_resolves_cache_guards() {
	state := &V3ModuleCacheState{
		native_declared_functions: {
			'owner': {
				'active_api': true
			}
		}
	}
	source := '#ifndef V3CACHE_PROGRAM_UNIT\nint active_api(void);\n#endif\n#ifndef V3CACHE_PROGRAM_UNIT\nint library_api(void);\n#endif\nint active_api(void);\n'
	pruned := prune_cached_native_function_prototypes(source, state, ['owner'])
	assert !pruned.contains('active_api')
	assert pruned.contains('int library_api(void);')
	assert !pruned.contains('V3CACHE_PROGRAM_UNIT')
}

fn test_prune_cached_native_function_prototypes_keeps_line_breaks_of_split_into_lines() {
	state := &V3ModuleCacheState{
		native_declared_functions: {
			'owner': {
				'active_api': true
			}
		}
	}
	// `\r\n` and a lone `\r` end lines too; every kept line ends with `\n`, the last
	// one included, and a guard is resolved even when it closes the source.
	source := 'int a;\r\nint active_api(void);\r\n\n  int b(void) ;  \rint c(void);\n#ifndef V3CACHE_PROGRAM_UNIT\nint library_api(void);\n#endif'
	pruned := prune_cached_native_function_prototypes(source, state, ['owner'])
	assert pruned == 'int a;\n\n  int b(void) ;  \nint c(void);\nint library_api(void);\n'
	// A guard that does not hold a prototype stays as it is.
	kept := '#ifndef V3CACHE_PROGRAM_UNIT\n#define X 1\n#endif\nint active_api(void);'
	assert prune_cached_native_function_prototypes(kept, state, ['owner']) == '#ifndef V3CACHE_PROGRAM_UNIT\n#define X 1\n#endif\n'
	assert prune_cached_native_function_prototypes('', state, ['owner']) == ''
}

fn test_prune_cached_native_function_prototypes_does_not_copy_declarations_without_native_functions() {
	// The declarations of the whole program go through this once for each module, and
	// the modules that declare no native function are most of them.
	state := &V3ModuleCacheState{
		native_declared_functions: {
			'owner': {
				'active_api': true
			}
		}
	}
	source := 'int a;\nint active_api(void);\n  int b(void) ;  \n\n#define X 1\n'
	kept := prune_cached_native_function_prototypes(source, state, ['other'])
	assert kept == source
	assert kept.str == source.str
	// A module that declares one still gets its own text.
	pruned := prune_cached_native_function_prototypes(source, state, ['owner'])
	assert pruned == 'int a;\n  int b(void) ;  \n\n#define X 1\n'
	// What the walk changes without a declared function is still changed: the line
	// breaks, a last line without one, and a cache guard around a prototype.
	assert prune_cached_native_function_prototypes('int a;\r\nint b;\rint c;\n', state, [
		'other',
	]) == 'int a;\nint b;\nint c;\n'
	assert prune_cached_native_function_prototypes('int a;\nint b;', state, ['other']) == 'int a;\nint b;\n'
	guarded := 'int a;\n  #ifndef V3CACHE_PROGRAM_UNIT\nint library_api(void);\n#endif\n'
	assert prune_cached_native_function_prototypes(guarded, state, ['other']) == 'int a;\nint library_api(void);\n'
	unresolved := '#ifndef V3CACHE_PROGRAM_UNIT\n#define X 1\n#endif\n'
	assert prune_cached_native_function_prototypes(unresolved, state, ['other']) == unresolved
	assert prune_cached_native_function_prototypes('', state, ['other']) == ''
}

fn test_cache_function_reference_counts_looks_up_only_candidate_shapes() {
	candidates := {
		'alpha__one': true
		'b':          true
	}
	counts := cache_function_reference_counts('alpha__one alpha__onex xalpha__one b bb b_ ab b', candidates)
	assert counts['alpha__one'] == 1
	assert counts['b'] == 2
	assert counts.len == 2
}

// Programs that share a module splice the compiler's imports into different modules, and the one of
// the closure runtime joins a header after a build compares it with the cached one.
fn test_module_does_not_look_changed_for_its_implicit_imports() {
	root := os.join_path(os.vtmp_dir(), 'v3_implicit_import_header_${os.getpid()}')
	os.mkdir_all(root)!
	previous := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	defer {
		if cache := previous {
			os.setenv('V3CACHE', cache, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	lib_source := os.join_path(root, 'lib.v')
	user_source := os.join_path(root, 'user.v')
	os.write_file(lib_source, 'module lib\n')!
	os.write_file(user_source, 'module user\nimport lib\n')!
	declarations := 'module lib\n\npub fn value() int\n\n'
	mut state := V3ModuleCacheState{
		manager:             modulecache.new_manager(@VEXEROOT, 'implicit imports', true, '', '')
		module_sources:      {
			'lib':     [lib_source]
			'user':    [user_source]
			'closure': [os.join_path(root, 'closure.v')]
		}
		module_dependencies: {
			'user': ['lib']
		}
		headers:             {
			'lib': declarations + 'import sync\n\n'
		}
	}
	cache_record_closure_dependencies({
		'lib': 'int lib__value() { return closure__closure_data(); }'
	}, '', unsafe { nil }, mut state)
	cached := state.headers['lib']
	assert cached.contains('builtin.closure')
	assert state.manager.ensure_dir()
	state.manager.write_header('lib', [lib_source], cached)!
	user := state.manager.entry('user', [user_source])
	state.objects['user'] = user.object
	a := flat.FlatAst.new()
	for header in [declarations, declarations + 'import sync\n\n', cached] {
		state.headers['lib'] = v3_header_with_cached_imports(&state, 'lib', header)
		assert state.headers['lib'] == cached, header
		os.write_file(user.object_stamp, 'stamp')!
		assert !invalidate_changed_cache_dependents(mut state, &a), header
		assert os.exists(user.object_stamp), header
	}
	// Another declaration is a change, and so is another version of the sources.
	changed := declarations + 'pub fn other() int\n\n'
	state.headers['lib'] = v3_header_with_cached_imports(&state, 'lib', changed)
	assert state.headers['lib'] == changed
	assert invalidate_changed_cache_dependents(mut state, &a)
	assert !os.exists(user.object_stamp)
	os.write_file(lib_source, 'module lib\nfn changed() {}\n')!
	edited := V3ModuleCacheState{
		manager:        modulecache.new_manager(@VEXEROOT, 'implicit imports', true, '', '')
		module_sources: state.module_sources.clone()
	}
	assert v3_header_with_cached_imports(&edited, 'lib', declarations) == declarations
}
