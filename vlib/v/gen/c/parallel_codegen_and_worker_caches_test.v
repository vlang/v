module c

import os
import strings
import v.cmdexec
import v.flat
import v.markused
import v.parser
import v.pref
import v.transform
import v.types
import v.util.cache_refresh
import v.workers

fn test_refresh_keeps_updated_module_flags_and_project_group_order() {
	mut a := flat.FlatAst.new()
	a.add_node(flat.Node{ kind: .file, value: os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample.v') })
	a.add_node(flat.Node{ kind: .module_decl, value: 'sample' })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-DMODULE=new') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-DADDED') })
	project := [
		cache_refresh.FlagGroup{ flags: ['-DSTART'], at_start: true, in_main: true },
		cache_refresh.FlagGroup{ flags: ['-DPROJECT', '-include', 'config.h'], in_main: true },
	]
	flags := cache_directive_flags_with_project(&a, @VEXEROOT, pref.target_from('linux', 'amd64') or { panic(err) }, map[string]string{}, project)
	assert flags == ['-DSTART', '-DMODULE=new', '-DADDED', '-DPROJECT', '-include', 'config.h']
}

fn test_refresh_deduplicates_project_groups_before_linker_filtering() {
	fresh := CFlagDirectiveGroup{ flags: ['-DDUP', '-L', 'library'], in_main: false }
	recorded := CFlagDirectiveGroup{ flags: ['-DDUP'], in_main: true, identity: fresh.flags.join('\x00') }
	assert ordered_c_flag_directive_groups([fresh, recorded]) == fresh.flags
}

fn test_project_flag_inventory_excludes_vlib_and_keeps_vlib_entry_files() {
	mut a := flat.FlatAst.new()
	module_file := os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample.v')
	entry_file := os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample_test.v')
	project_file := os.join_path(os.vtmp_dir(), 'project', 'main.v')
	for file in [module_file, entry_file, project_file] {
		a.add_node(flat.Node{ kind: .file, value: file })
		a.add_node(flat.Node{
			kind:  .module_decl
			value: if file == module_file {
				'sample'
			} else {
				'main'
			}
		})
		a.add_node(flat.Node{
			kind:  .directive
			value: 'flag'
			typ:   flat.source_type_id(if file == module_file {
				'-DMODULE'
			} else {
				'-DPROJECT'
			})
		})
	}
	groups := cache_project_flag_groups(&a, @VEXEROOT, pref.target_from('linux', 'amd64') or { panic(err) }, map[string]string{}, {
		entry_file: true
	})
	assert groups.len == 2
	assert groups.all(it.flags == ['-DPROJECT'] && it.in_main)
}

fn generate_import_cache_reuse_source(mut g FlatGen) string {
	source_path := os.join_path(os.temp_dir(), 'v3_import_cache_reuse_${os.getpid()}.v')
	os.write_file(source_path, 'fn main() {
	println(1)
}
') or {
		panic(err)
	}
	defer {
		os.rm(source_path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	defer { a.free_parents() }
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	// Serial generation: it has no function dispatch that resets lookup caches.
	return g.gen_with_used_options(a, used_fns, &tc, true)
}

// One FlatGen may generate more than one program. The import front caches keep
// answers, including misses, from the previous program's checker; a new
// generation must not resolve imports through them.
fn test_import_caches_do_not_survive_into_the_next_generation() {
	mut first_a := flat.FlatAst.new()
	mut first_tc := types.TypeChecker.new(&first_a)
	first_tc.file_imports['shared.v\nmodel'] = 'first.model'
	mut g := FlatGen.new()
	g.a = &first_a
	g.tc = &first_tc
	assert g.cached_file_import('shared.v', 'model')? == 'first.model'
	assert g.tc.file_selective_import_ids_by_name('shared.v', 'Item') == none

	c_source := generate_import_cache_reuse_source(mut g)
	// A Windows target has a wide entry point, see windows_entry_point_test.v.
	entry_point := if g.target.os == 'windows' { 'int wmain(' } else { 'int main(' }
	assert c_source.contains(entry_point), c_source
	// The same file/alias keys now resolve through the new program's checker.
	g.tc.file_imports['shared.v\nmodel'] = 'second.model'
	item_id := flat.source_type_id('second.Item')
	g.tc.selective_import_files['shared.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Item'): [item_id]
		}
	}
	assert g.cached_file_import('shared.v', 'model')? == 'second.model'
	assert g.tc.file_selective_import_ids_by_name('shared.v', 'Item')? == [item_id]
}

fn test_normalize_call_key_cache_follows_alternating_file_and_module_contexts() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.fn_param_types['first.target'] = []types.Type{}
	tc.fn_param_types['second.target'] = []types.Type{}
	tc.selective_import_files['first.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('target'): [flat.source_type_id('first.target')]
		}
	}
	tc.selective_import_files['second.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('target'): [flat.source_type_id('second.target')]
		}
	}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	for _ in 0 .. 3 {
		tc.cur_module = 'main'
		tc.cur_file = 'first.v'
		assert g.normalize_call_key('target') == 'first.target'
		assert g.normalize_call_key('target') == 'first.target'
		tc.cur_file = 'second.v'
		assert g.normalize_call_key('target') == 'second.target'
		tc.cur_file = 'shared.v'
		tc.cur_module = 'first'
		assert g.normalize_call_key('target') == 'first.target'
		tc.cur_module = 'second'
		assert g.normalize_call_key('target') == 'second.target'
	}
}

fn test_normalize_call_key_worker_cache_has_independent_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.fn_param_types['first.target'] = []types.Type{}
	tc.fn_param_types['second.target'] = []types.Type{}
	tc.cur_module = 'first'
	tc.cur_file = 'shared.v'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.normalize_call_key('target') == 'first.target'
	mut worker := g.new_parallel_worker(1)
	assert worker.normalize_call_cache != g.normalize_call_cache
	worker.tc.cur_module = 'second'
	assert worker.normalize_call_key('target') == 'second.target'
	assert g.normalize_call_key('target') == 'first.target'
	assert g.normalize_call_cache.module == 'first'
}

fn test_source_type_recent_cache_preserves_zero_keys_and_cached_misses() {
	mut cache := ContextSourceTypeLookupCache{}
	assert cache.get(0) == none
	assert cache.get(1) == none
	cache.put(0, 0)
	cache.put(1, 42)
	assert cache.get(0)? == 0
	assert cache.get(1)? == 42
	cache.put(1, 0)
	cache.put(2, 3)
	assert cache.get(1)? == 0
	assert cache.get(3) == none
	cache.put(0, 19)
	cache.put(2, 3)
	assert cache.get(0)? == 19
}

fn test_source_type_recent_cache_collisions_repopulate_from_the_full_map() {
	mut cache := ContextSourceTypeLookupCache{}
	for i in 0 .. 512 {
		cache.put(u32(i), u32(i * 3))
	}
	for i in 0 .. 512 {
		assert cache.get(u32(i))? == u32(i * 3)
		slot := int(u32(i) & 63)
		assert cache.recent[slot].valid
		assert cache.recent[slot].name == u32(i)
	}
	for _ in 0 .. 4 {
		for name in [u32(0), 64, 128, 192, 256, 320, 384, 448] {
			assert cache.get(name)? == name * 3
		}
	}
	cache.put(64, 0)
	assert cache.get(0)? == 0
	assert cache.get(64)? == 0
	assert cache.get(512) == none
}

fn test_source_type_recent_cache_context_changes_clear_all_cache_layers() {
	mut cache := ContextSourceTypeLookupCache{}
	cache.select_context('first.v', 'first')
	cache.put(0, 0)
	cache.put(1, 42)
	cache.select_context('first.v'.clone(), 'first'.clone())
	assert cache.get(0)? == 0
	assert cache.get(1)? == 42
	for context in [['second.v', 'first'], ['second.v', 'second'], ['first.v', 'first']] {
		cache.select_context(context[0], context[1])
		assert !cache.last_valid
		assert cache.entries.len == 0
		for entry in cache.recent {
			assert !entry.valid
		}
		assert cache.get(0) == none
		assert cache.get(1) == none
		cache.put(0, 0)
		cache.put(1, 43)
	}
}

fn test_source_type_recent_cache_workers_and_scratch_batches_are_private() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.enum_selector_cache.select_context('same.v', 'main')
	g.enum_selector_cache.put(1, 2)
	mut worker := g.new_parallel_worker(1)
	assert worker.enum_selector_cache != g.enum_selector_cache
	assert worker.enum_selector_cache.get(1) == none
	worker.enum_selector_cache.select_context('same.v', 'main')
	worker.enum_selector_cache.put(1, 3)
	assert g.enum_selector_cache.get(1)? == 2
	assert worker.enum_selector_cache.get(1)? == 3
	own := g.enum_selector_cache
	saved := g.begin_scratch_lookup_caches()
	assert g.enum_selector_cache != own
	assert g.enum_selector_cache.get(1) == none
	g.enum_selector_cache.select_context('same.v', 'main')
	g.enum_selector_cache.put(1, 4)
	g.restore_scratch_lookup_caches(saved)
	assert g.enum_selector_cache == own
	assert g.enum_selector_cache.get(1)? == 2
	g.reset_context_lookup_caches()
	assert g.enum_selector_cache != own
	assert g.enum_selector_cache.get(1) == none
}

enum CgenModePool {
	lazy
	empty
	available
	failed
}

struct CgenModeOutput {
	code                string
	literals            []string
	fn_names            []string
	scoped              bool
	parallel            bool
	pool_present        bool
	pool_size           int
	pool_tasks          u64
	type_names_present  bool
	field_index_present bool
mut:
	launches      u64
	launch_errors u64
}

fn cgen_mode_restore_env(name string, previous ?string) {
	if value := previous {
		os.setenv(name, value, true)
	} else {
		os.unsetenv(name)
	}
}

fn cgen_mode_source() string {
	mut source := strings.new_builder(20_000)
	source.writeln('module main

const source_label = "constant literal"

__global runtime_label = initial_label()

struct Holder {
	label string = "field default literal"
}

type LabelFn = fn () string

fn initial_label() string { return "global initializer literal" }
fn fixed_row() [2]int { return [1, 2]! }
fn pair() (int, string) { return 3, "tuple literal" }
fn optional_value() ?int { return 4 }
')
	// Exceed the scoped-body threshold so this compares the serial preparation
	// path with the default dispatcher, including chunk publication and remapping.
	for i in 0 .. 130 {
		source.writeln('fn helper_${i}() string { return "body literal ${i}" }')
	}
	source.writeln('fn main() {
	holder := Holder{}
	row := fixed_row()
	value, label := pair()
	optional := optional_value() or { 0 }
	callback := LabelFn(helper_0)
	_ = callback()
	_ = holder.label
	_ = row[0] + value + optional
	_ = label
	_ = source_label
	_ = runtime_label
')
	for i in 0 .. 130 {
		source.writeln('\t_ = helper_${i}()')
	}
	source.writeln('}')
	return source.str()
}

fn cgen_mode_generate(source string, pool_mode CgenModePool, no_parallel bool) CgenModeOutput {
	mut prefs := pref.new_preferences()
	prefs.enable_globals = true
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_text('cgen_mode.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.enable_globals = true
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used, _ := markused.mark_all_used_with_generic_usage(a, tc, [])
	match pool_mode {
		.lazy {}
		.empty { a.worker_pool = workers.new(0) }
		.available { a.worker_pool = workers.new(2) }
		.failed {
			previous := os.getenv_opt('V3_TEST_PTHREAD_CREATE_FAIL')
			os.setenv('V3_TEST_PTHREAD_CREATE_FAIL', 'pool:all', true)
			a.worker_pool = workers.new(2)
			cgen_mode_restore_env('V3_TEST_PTHREAD_CREATE_FAIL', previous)
		}
	}
	defer { a.close_workers() }
	mut g := FlatGen.new()
	g.set_skip_generics(true)
	g.set_scope_parallel_workers(true)
	code := g.gen_with_used_options(a, used, &tc, no_parallel)
	mut result := CgenModeOutput{
		code:                code
		literals:            g.str_lits.clone()
		fn_names:            g.used_fn_names.clone()
		scoped:              g.scope_parallel_workers
		parallel:            g.parallel_used
		pool_present:        !isnil(a.worker_pool)
		pool_size:           a.worker_count()
		pool_tasks:          a.worker_tasks_run()
		type_names_present:  !isnil(g.type_name_short_index)
		field_index_present: !isnil(g.struct_field_index_base)
	}
	if !isnil(a.worker_pool) {
		stats := a.worker_pool.stats()
		result.launches = stats.launch_attempts
		result.launch_errors = stats.launch_failures
	}
	return result
}

fn test_codegen_pool_states_match_serial_literals_and_scoped_bodies() {
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer { cgen_mode_restore_env('VJOBS', previous_jobs) }
	source := cgen_mode_source()
	serial := cgen_mode_generate(source, .empty, true)
	check_codegen_with_empty_pool(source, serial)
	check_codegen_after_pool_launch_failure(source, serial)
	check_codegen_with_available_workers(source, serial)
}

fn check_codegen_with_empty_pool(source string, serial CgenModeOutput) {
	default_mode := cgen_mode_generate(source, .empty, false)
	assert default_mode.code == serial.code
	assert default_mode.literals == serial.literals
	assert default_mode.fn_names == serial.fn_names
	assert default_mode.scoped
	assert !default_mode.parallel
	assert default_mode.pool_present
	assert default_mode.pool_size == 0
	assert default_mode.pool_tasks == 0
	$if !v3_no_parallel ? {
		// Runtime serial preparation interns the complete AST literal table.
		assert default_mode.literals.contains('constant literal')
	}
	// Constants use inline storage even when complete-AST interning is compiled out.
	assert default_mode.code.contains('source_label = (string){(u8*)"constant literal", 16, 1};')
	field_literal_id := default_mode.literals.index('field default literal')
	assert field_literal_id >= 0
	assert default_mode.code.contains('.label = _str_${field_literal_id}')
	assert default_mode.literals.contains('field default literal')
	assert default_mode.literals.contains('body literal 129')
	assert default_mode.code.contains(' fixed_row(')
	assert default_mode.code.contains(' optional_value(')
	// Completed generation drains the scratch segments into the returned C.
	// Check that every published body still refers to its owned literal table.
	for i in 0 .. 130 {
		header := 'string helper_${i}(void) {'
		assert default_mode.code.contains(header), header
		body := default_mode.code.all_after_last(header).all_before('\n}')
		literal_id := default_mode.literals.index('body literal ${i}')
		assert literal_id >= 0
		assert body.contains('return _str_${literal_id};'), body
	}
}

fn check_codegen_after_pool_launch_failure(source string, serial CgenModeOutput) {
	failed := cgen_mode_generate(source, .failed, false)
	assert failed.code == serial.code
	assert failed.literals == serial.literals
	assert failed.fn_names == serial.fn_names
	assert failed.launches == 2
	assert failed.launch_errors == 2
	assert failed.pool_size == 0
	assert failed.pool_tasks == 0
	assert failed.scoped
	assert !failed.parallel
}

fn test_one_job_codegen_keeps_a_lazy_pool_and_matches_explicit_serial() {
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '1', true)
	defer { cgen_mode_restore_env('VJOBS', previous_jobs) }
	source := cgen_mode_source()
	serial := cgen_mode_generate(source, .lazy, true)
	default_mode := cgen_mode_generate(source, .lazy, false)
	assert serial.type_names_present
	assert default_mode.type_names_present
	assert serial.field_index_present
	assert default_mode.field_index_present
	assert default_mode.code == serial.code
	assert default_mode.literals == serial.literals
	assert default_mode.fn_names == serial.fn_names
	assert !default_mode.pool_present
	assert !default_mode.parallel
	assert default_mode.scoped
}

fn check_codegen_with_available_workers(source string, serial CgenModeOutput) {
	available := cgen_mode_generate(source, .available, false)
	assert available.code == serial.code
	assert available.literals == serial.literals
	assert available.fn_names == serial.fn_names
	assert available.scoped
	$if v3_no_parallel ? {
		assert !available.parallel
		assert available.pool_tasks == 0
	} $else {
		if available.pool_size > 0 {
			assert available.parallel
			assert available.pool_tasks > 0
		}
	}
}

fn test_multijob_codegen_preserves_lazy_pool_creation() {
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer { cgen_mode_restore_env('VJOBS', previous_jobs) }
	source := cgen_mode_source()
	serial := cgen_mode_generate(source, .lazy, true)
	default_mode := cgen_mode_generate(source, .lazy, false)
	assert default_mode.code == serial.code
	assert default_mode.literals == serial.literals
	assert !serial.pool_present
	assert default_mode.scoped
	$if v3_no_parallel ? {
		assert !default_mode.pool_present
		assert !default_mode.parallel
	} $else {
		assert default_mode.pool_present
		if default_mode.pool_size > 0 {
			assert default_mode.parallel
		}
	}
}

// The generated C must not depend on how many jobs the compiler uses. Later
// stages append synthesized nodes, here the `typeof(x).name` literals of the
// `name_of[T]` instances, in the order their parallel workers finish; only
// function bodies use the closures' `fn (i64) i64` type, which a declaration
// task running beside the body workers cannot see; and the serial transform
// reaches the `Shape` equality helper with a temporary counter that the
// consts advanced.
fn test_generated_c_does_not_depend_on_the_job_count() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_job_count_independent_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	// Enough functions for the parallel transform and the parallel cgen dispatch.
	fn_count := 160
	mut source := strings.new_builder(60_000)
	source.writeln('module main

struct Point {
	x int
	y string
}

type Shape = Point | int

const points = [Point{
	x: 1
	y: "a"
}]
const lookup = {
	"a": 1
}

fn name_of[T](x T) string {
	return typeof(x).name
}

fn same(a Shape, b Shape) bool {
	return a == b
}
')
	for i in 0 .. fn_count {
		source.writeln('struct Left${i} {
	x int
}

struct Right${i} {
	y string
}

type Pick${i} = Left${i} | Right${i}

fn work_${i}(n i64) string {
	p := if n > ${i} { Pick${i}(Left${i}{ x: int(n) }) } else { Pick${i}(Right${i}{ y: "r" }) }
	add := fn [n] (x i64) i64 {
		return x + n + ${i}
	}
	return name_of(p) + "\${add(1)}"
}
')
	}
	source.writeln('fn main() {\n\tmut total := lookup["a"]')
	for i in 0 .. fn_count {
		source.writeln('\ttotal += work_${i}(${i % 7}).len')
	}
	source.writeln('\tprintln(same(Shape(points[0]), Shape(total)))\n\tprintln(total)\n}')
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, source.str()) or { panic(err) }
	mut first := ''
	for jobs in ['1', '2', '8'] {
		c_file := os.join_path(test_dir, 'main_${jobs}.c')
		generated := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o', c_file, v_file],
			test_dir, {
				'VJOBS': jobs
			})
		assert generated.exit_code == 0, 'VJOBS=${jobs}: ${generated.output}'
		code := os.read_file(c_file) or { panic(err) }
		assert code.contains('"Pick${fn_count - 1}"'), 'VJOBS=${jobs}'
		assert code.contains('(*_fn_ptr_'), 'VJOBS=${jobs}'
		assert code.contains('__sum_eq_res_'), 'VJOBS=${jobs}'
		if first.len == 0 {
			first = code
			continue
		}
		assert code == first, 'VJOBS=${jobs} generated different C than VJOBS=1'
	}
}

fn test_parallel_codegen_preserves_c_function_names_shadowed_by_locals() ! {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_c_function_shadow_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer { os.rmdir_all(test_dir) or {} }
	os.write_file(os.join_path(test_dir, 'native.h'),
		'static int backend_probe(int value) { return value + 1; }\n')!
	source := os.join_path(test_dir, 'main.c.v')
	os.write_file(source, '#include "@DIR/native.h"\nfn C.backend_probe(value i32) i32\nfn main() {\n backend_probe := C.backend_probe(41)\n callback := C.backend_probe\n if backend_probe != 42 || callback(7) != 8 { panic("C function was shadowed") }\n println(backend_probe)\n}\n')!
	program := os.join_path(test_dir, 'program')
	exe := program + $if windows { '.exe' } $else { '' }
	c_file := '${program}.c'
	// The explicit C backend keeps the input used by the native compiler.
	mut args := ['-nocache', '-no-retry-compilation', '-b', 'c']
	// Linux native builds infer libc, while C-only builds need it spelled out.
	$if linux && glibc ? {
		args << '-glibc'
	} $else $if linux && musl ? {
		args << '-musl'
	}
	// vtest-self removes VFLAGS before executing tests. Keep the Ubuntu musl
	// toolchain and GC mode explicit for these nested native builds.
	if os.getenv('V_CI_UBUNTU_MUSL') != '' {
		args << ['-cc', 'musl-gcc', '-gc', 'none', '-d', 'use_bundled_libgc']
	} else if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
		// C-only output does not select bundled TinyCC the way a native build does.
		args << ['-cc', @CCOMPILER, '-gc', 'none']
	}
	args << '-o'
	mut checked_sources := map[string]bool{}
	for jobs in ['1', '2', '4'] {
		for no_fused_prep in ['', '1'] {
			environment := {
				'VJOBS':               jobs
				'V3_NO_PAR_CGEN_PREP': no_fused_prep
			}
			label := 'VJOBS=${jobs}, no fused prep=${no_fused_prep}'
			if checked_sources.len > 0 {
				generated := cmdexec.run_in_merged_with_env(@VEXE, [...args, c_file, source],
					test_dir, environment)
				assert generated.exit_code == 0, '${label}: ${generated.output}'
				code := os.read_file(c_file)!
				// Every setting exercises code generation. Identical C shares a runtime check.
				if code in checked_sources {
					continue
				}
			}
			build := cmdexec.run_in_merged_with_env(@VEXE, [...args, program, source], test_dir,
				environment)
			assert build.exit_code == 0, '${label}: ${build.output}'
			run := cmdexec.run(exe, [])
			assert run.exit_code == 0, '${label}: ${run.output}'
			assert run.output.trim_space() == '42', '${label}: ${run.output}'
			checked_sources[os.read_file(c_file)!] = true
		}
	}
}
