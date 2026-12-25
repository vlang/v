// vtest batch: allowed
module c

import os
import v.cmdexec
import v.flat
import v.markused
import v.parser
import v.pref
import v.transform
import v.types
import v.util.vtest

fn test_boxed_storage_free_matches_allocator_mode() {
	mut g := FlatGen.new()
	assert g.ownership_free_call('object') == 'v_free(object);'
	g.detached_spawn_drop = true
	assert g.ownership_free_call('object') == 'v_free(object);'
	g.compile_defines = ['vgc']
	assert g.ownership_free_call('object') == 'v_free(object);'
	g.compile_defines = ['gcboehm']
	assert g.ownership_free_call('object') == 'v_gc_free(object);'
	g.compile_defines = ['prealloc']
	assert g.ownership_free_call('object') == 'v_free(object);'
}

fn test_detached_spawn_error_uses_v_allocator_free() ! {
	dir := os.join_path(os.vtmp_dir(), 'detached_error_allocator_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	c_source := os.join_path(dir, 'main.c')
	os.write_file(source, "fn work() ! { return error('closed') }\nfn main() { spawn work() }\n")!
	result := os.exec([@VEXE, '-nocache', '-os', 'windows', '-gc', 'none', '-o', c_source, source])
	assert result.exit_code == 0, result.output
	generated := os.read_file(c_source)!
	wrapper := generated.all_after('static void* work_thread_wrapper_detached(void* arg) {').all_before('return NULL; }')
	assert wrapper.contains('v_free((((__tr).err)._object));'), wrapper
	assert !wrapper.contains('__v_thread_free('), wrapper
	runtime := generated.split_into_lines().filter(it.starts_with('static DWORD WINAPI __v_windows_detached_thread_start')).first()
	assert runtime.contains('__v_thread_free(raw_context)'), runtime
	assert runtime.contains('__v_thread_free(result)'), runtime
	allocator_free := detached_cleanup_function_body(generated, 'v_free')
	assert allocator_free.contains('free_impl(ptr, true)'), allocator_free
	manual_free := detached_cleanup_function_body(generated, 'free_impl')
	assert manual_free.contains('_aligned_free(ptr)'), manual_free
}

fn detached_cleanup_function_body(generated string, name string) string {
	for line in generated.split_into_lines() {
		if line.contains('${name}(') && line.ends_with(' {') {
			return generated.all_after(line).all_before('\n}')
		}
	}
	panic('missing generated function ${name}')
}

fn test_detached_spawn_nested_error_cleanup_compiles_as_c11() ! {
	// This checks a Clang diagnostic. A Windows `clang` usually targets the MSVC
	// ABI, which V cannot build Windows programs with.
	$if windows {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	dir := os.join_path(os.vtmp_dir(), 'detached_error_cleanup_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'struct NestedError { cause IError }
fn (e NestedError) msg() string { return e.cause.msg() }
fn (e NestedError) code() int { return 1 }
interface Container { cause IError }
type Choice = NestedError | int
fn fail() ! { return NestedError{cause: error("nested")} }
fn boxed() Container { return NestedError{cause: error("boxed")} }
fn choice() Choice { return NestedError{cause: error("choice")} }
fn main() {
	spawn fail()
	spawn boxed()
	spawn choice()
}
')!
	// Modern Clang accepts declarations after case labels as a C23 extension;
	// older macOS CI compilers reject them. Exercise uncached, cold and warm builds.
	for mode in ['uncached', 'cold', 'warm'] {
		mut args := ['-cc', cc, '-cstrict', '-show-c-output', '-cflags',
			'-std=gnu11 -Wc23-extensions -Wno-unknown-warning-option', '-o',
			os.join_path(dir, 'program')]
		if mode == 'uncached' {
			args << '-nocache'
		}
		$if linux {
			if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				args << ['-gc', 'none']
				$if glibc ? {
					args << '-glibc'
				}
			}
		}
		args << source
		result := cmdexec.run_in_merged_with_env(@VEXE, args, dir, {
			'V3CACHE': os.join_path(dir, 'cache')
			'VJOBS':   '1'
		})
		assert result.exit_code == 0, '${mode}: ${result.output}'
		assert !result.output.contains('label followed by a declaration'), '${mode}: ${result.output}'
	}
}

fn test_detached_spawn_cleanup_reaches_deep_thread_results() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	mut name := 'int'
	for _ in 0 .. 18 {
		name = 'thread ${name}'
	}
	cleanup := g.detached_spawn_result_cleanup(tc.parse_type(flat.source_type_id(name)), 'result', 0)
	assert cleanup.count('__v_thread_join') == 18, cleanup
}

fn test_detached_spawn_cleanup_uses_sum_type_and_variant_drops() {
	for sum_name in ['Box[[2]string]', 'model.Box[[2]string]'] {
		mut ast := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&ast)
		tc.sum_types.set(flat.source_type_id(sum_name), ['[2]string', 'int'])
		tc.cur_module = 'builtin'
		tc.cur_file = 'builtin.v'
		mut g := FlatGen.new()
		g.a = &ast
		g.tc = &tc
		g.detached_spawn_drop = true
		sum_id := flat.source_type_id(sum_name)
		cleanup := g.detached_spawn_aggregate_cleanup(tc.parse_canonical_type(sum_id), 'result')
		generated := g.spawn_wrapper_defs.join('\n')
		helper_name := g.ownership_recursive_drop_helper_name(sum_id)
		sum_c_type := g.cname(sum_name)
		assert sum_c_type != g.struct_cname(sum_name)
		assert generated.count('(${sum_c_type}* _value)') == 2, generated
		assert generated.contains('switch ((*_value).typ)'), generated
		assert generated.contains('string__free('), generated
		// The helper expands its own sum once; the call site uses that helper.
		assert !generated.contains('${helper_name}(&(*_value))'), generated
		assert cleanup.contains('(void*)&(result)'), cleanup
		assert cleanup.contains('${helper_name}(&_drop_sum'), cleanup
		assert cleanup.contains('memcpy(_drop_sum_storage'), cleanup
		assert tc.cur_module == 'builtin'
		assert tc.cur_file == 'builtin.v'
	}
}

fn test_manual_free_value_receiver_in_selector_and_lowered_calls() ! {
	source := 'struct Resource {}
@[unsafe]
fn (mut value Resource) free() {
	unsafe { free(value) }
}
fn main() {
	mut value := Resource{}
	unsafe { value.free() }
}
'
	for lowered in [false, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_text('manual_free_receiver.v', source)
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.check_semantics()
		assert tc.errors.len == 0, tc.errors.str()
		if lowered {
			transform.transform(mut a, &tc)
			tc.annotate_types()
		}
		used := markused.mark_used(a, tc)
		mut g := FlatGen.new()
		g.set_target(pref.target_from('linux', 'amd64')!)
		generated := g.gen_with_used_options(a, used, &tc, true)
		assert generated.contains('Resource__free((main__Resource*)memdup_noscan(&value,'), generated
		assert !generated.contains('Resource__free(&value)'), generated
	}
}

fn test_manual_free_shadowing_with_unchanged_method_body() ! {
	root := os.join_path(os.vtmp_dir(), 'manual_free_selected_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	freefn := os.join_path(root, 'freefn.vh')
	shadowdrop := os.join_path(root, 'shadowdrop.vh')
	main := os.join_path(root, 'main.v')
	os.write_file(freefn, 'module freefn
pub fn free(_ voidptr)
')!
	os.write_file(main, 'import shadowdrop
fn main() {
	mut shadow := shadowdrop.Resource{value: 21}
	shadow.free()
}
')!
	for declaration in ['import freefn { free }', 'pub fn free(_ voidptr) {}', ''] {
		os.write_file(shadowdrop, 'module shadowdrop
${declaration}
pub struct Resource {
pub mut:
	value int
}
pub fn (mut value Resource) free() {
	value.value = 22
	unsafe { free(value) }
}
')!
		for lowered in [false, true] {
			mut p := parser.Parser.new(pref.new_preferences())
			mut a := p.parse_files([freefn, shadowdrop, main])
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := types.TypeChecker.new(a)
			tc.collect(a)
			// Incremental builds check the edited program, leaving the cached
			// method body without resolved call names for its free call.
			tc.check_semantics_selected({
				'main': true
			})
			assert tc.errors.len == 0, tc.errors.str()
			if lowered {
				transform.transform(mut a, &tc)
				tc.annotate_types()
			}
			used := markused.mark_used(a, tc)
			mut g := FlatGen.new()
			g.set_target(pref.target_from('linux', 'amd64')!)
			generated := g.gen_with_used_options(a, used, &tc, true)
			if declaration.len == 0 {
				assert generated.contains('shadowdrop__Resource__free((shadowdrop__Resource*)memdup_noscan(&shadow,'), generated
			} else {
				assert generated.contains('shadowdrop__Resource__free(&shadow)'), generated
			}
		}
	}
}

fn test_manual_free_imported_receivers_in_cold_and_warm_cache() ! {
	cc := os.find_abs_path_of_executable('gcc') or {
		os.find_abs_path_of_executable('clang') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'manual_free_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'manual_free_cache' }\n")!
	for name, source in {
		'selfdrop':   'module selfdrop
pub struct Resource {
pub mut:
	value int
}
@[unsafe]
pub fn (mut value Resource) free() {
	value.value = -1
	unsafe { free(voidptr((value))) }
}
'
		'childdrop':  'module childdrop
pub struct Resource {
pub:
	child &u8
pub mut:
	value int
}
@[unsafe]
pub fn (mut value Resource) free() {
	unsafe { free(value.child) }
	value.value = 34
}
'
		'freefn':     'module freefn
pub fn free(_ voidptr) {}
'
		'shadowdrop': 'module shadowdrop
import freefn { free }
pub struct Resource {
pub mut:
	value int
}
pub fn (mut value Resource) free() {
	free(value)
	value.value = 22
}
'
	} {
		os.mkdir_all(os.join_path(root, name))!
		os.write_file(os.join_path(root, name, 'resource.v'), source)!
	}
	source := os.join_path(root, 'main.v')
	executable := os.join_path(root, 'probe')
	for mode in ['uncached', 'cold', 'warm'] {
		os.write_file(source, 'import selfdrop
import childdrop
import shadowdrop
fn main() {
	mut owned := selfdrop.Resource{value: 13}
	unsafe { owned.free() }
	assert owned.value == 13
	mut child := childdrop.Resource{child: unsafe { malloc(1) }, value: 17}
	unsafe { child.free() }
	assert child.value == 34
	mut shadow := shadowdrop.Resource{value: 21}
	shadow.free()
	assert shadow.value == 22
	println("${mode}")
}
')!
		mut args := ['-no-retry-compilation', '-cc', cc, '-gc', 'none', '-show-timings', '-o',
			executable]
		if mode == 'uncached' {
			args << '-nocache'
			$if linux {
				if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
					args << ['-d', 'no_segfault_handler']
				}
			}
		}
		args << source
		compiled := cmdexec.run_in_merged_with_env(@VEXE, args, root, {
			'VFLAGS':                              ''
			'V3CACHE':                             os.join_path(root, 'cache')
			'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
			'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
			'VJOBS':                               '2'
		})
		assert compiled.exit_code == 0, '${mode}: ${compiled.output}'
		// The module cache trusts only the bundled TinyCC and compilers in /usr/bin or
		// /bin (v_native_compiler_cacheable_in_root), so a Windows gcc builds uncached.
		$if !windows {
			if mode == 'warm' {
				header_count := compiled.output.all_after('parsed .vh files').trim_space().all_before(' ').int()
				assert header_count > 0, compiled.output
			}
		}
		run := os.exec([executable])
		assert run.exit_code == 0, '${mode}: ${run.output}'
		assert run.output.trim_space() == mode, run.output
	}
}

fn test_sum_fixed_array_pointer_storage_and_addressable_projection() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.sum_types.set(flat.source_type_id('Recursive'), ['int', '&[2]Recursive', '&int'])
	tc.type_aliases.set_id(flat.source_type_id('PairPointer'), flat.source_type_id('&[2]Recursive'))
	tc.sum_types.set(flat.source_type_id('Aliased'), ['int', 'PairPointer'])
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.emit_sum_type(flat.source_type_id('Recursive'))
	g.emit_sum_type(flat.source_type_id('Aliased'))
	declarations := g.sb.str()
	assert declarations.contains('void* _ptr__2Recursive;')
	assert declarations.contains('void* PairPointer;')
	assert declarations.contains('i64* _ptr__int;')
	assert !declarations.contains('Array_fixed_Recursive_2* _ptr__2Recursive;')
	slot_type := g.sum_pointer_slot_type(tc.parse_canonical_type(flat.source_type_id('&[2]Recursive')))
	assert !g.fn_ptr_nested_typedef_ready('${slot_type}*')
	// The same canonical array gets one typed slot view even through an alias.
	g.sb.clear()
	g.fixed_array_typedefs()
	g.sum_pointer_slot_typedefs()
	typedefs := g.sb.str()
	assert typedefs.contains('typedef Recursive Array_fixed_Recursive_2[2];')
	assert typedefs.count('__attribute__((may_alias))') == 1
	array_index := typedefs.index('typedef Recursive Array_fixed_Recursive_2[2];') or { panic('missing array typedef') }
	slot_index := typedefs.index('__v_sum_fixed_pointer_') or { panic('missing slot typedef') }
	assert array_index < slot_index
	assert g.fn_ptr_nested_typedef_ready('${slot_type}*')
	indirect := tc.parse_canonical_type(flat.source_type_id('&&[2]Recursive'))
	assert g.value_c_type(indirect) == '${slot_type}*'
	assert g.callback_c_type(indirect) == '${slot_type}*'
	assert g.fn_return_type_name(indirect) == '${slot_type}*'
	assert g.cast_c_type(indirect) == '${slot_type}*'
	base := a.add_node(flat.Node{ kind: .ident, value: 'wrapped', typ: flat.source_type_id('Recursive') })
	field := flat.Node{ kind: .selector, value: '_ptr__2Recursive', op: .dot }
	g.sb.clear()
	assert g.gen_erased_sum_pointer_selector(field, base, tc.parse_canonical_type(flat.source_type_id('Recursive')), true)
	assert g.sb.str() == '(*(${slot_type}*)&((wrapped)._ptr__2Recursive))'
}

// Both probe tests use one ownership compiler, built at most once per test program.
const sum_fixed_pointer_compiler_dir = os.join_path(os.vtmp_dir(),
	'sum_fixed_pointer_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rmdir_all(sum_fixed_pointer_compiler_dir) or {}
}

fn sum_fixed_pointer_libc_flags() []string {
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			return ['-d', 'glibc']
		}
	}
	return []
}

fn sum_fixed_pointer_signal_flags() []string {
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			return ['-d', 'no_segfault_handler']
		}
	}
	return []
}

fn test_raw_recursive_fixed_array_pointer_variants_preserve_shared_mutation() {
	dir := os.join_path(os.vtmp_dir(), 'sum_fixed_pointer_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'model'))!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'sum_fixed_pointer' }")!
	model := 'module model
pub type Node = int | &[2]Node
pub type PairPointer = &[2]Node
pub type Owner = int | PairPointer
pub fn wrap(value PairPointer) Owner { return Owner(value) }
pub fn pointer(value Owner) PairPointer { return value as PairPointer }
pub fn replace(mut value PairPointer, other PairPointer) { value = other }
pub fn rebind(mut value Owner, other PairPointer) {
 if mut value is PairPointer {
  // This fixture stores only borrowed pointers, so it can expose the slot explicitly.
  slot := unsafe { &value }
  replace(mut *slot, other)
 } else { assert false }
}
'
	os.write_file(os.join_path(dir, 'model', 'model.v'), model)!
	source := 'import model
type Node = int | &[2]Node
type Nested = int | &[2][2]Node
fn pointer(value Node) &[2]Node { return value as &[2]Node }
fn pair_first(value &[2]Node) int { return (*value)[0] as int }
fn change_first(mut value &[2]Node) { unsafe { (*value)[0] = Node(11) } }
fn replace(mut value &[2]Node, other &[2]Node) { value = other }
type SlotCallback = fn (&&[2]Node) &&[2]Node
struct SlotHolder { slot &&[2]Node
 callback SlotCallback @[required] }
fn identity_slot(value &&[2]Node) &&[2]Node { return value }
fn store_slot(value &&[2]Node, other &[2]Node) { unsafe { *value = other } }
fn rebind(mut value Node, other &[2]Node) {
 if mut value is &[2]Node {
  slot := unsafe { &value }
  callback := identity_slot
  returned := callback(slot)
  holder := SlotHolder{slot: returned, callback: SlotCallback(identity_slot)}
  assert voidptr(slot) == voidptr(holder.slot)
  callback_slot := holder.callback(holder.slot)
  assert voidptr(callback_slot) == voidptr(slot)
  store_slot(callback_slot, other)
  replace(mut *slot, other)
 } else { assert false }
}
fn main() {
 mut first := [Node(1), Node(2)]!
 mut second := [Node(7), Node(8)]!
 first_ptr := unsafe { &first }
 second_ptr := unsafe { &second }
 mut wrapped := Node(first_ptr)
 assert voidptr(pointer(wrapped)) == voidptr(first_ptr)
 if mut wrapped is &[2]Node {
  slot := unsafe { &wrapped }
  change_first(mut *slot)
  assert pair_first(wrapped) == 11
 } else { assert false }
 assert (first[0] as int) == 11
 copies := [wrapped].clone()
 assert voidptr(pointer(copies[0])) == voidptr(first_ptr)
 assert copies[0].str() == "Node(&[<circular>, <circular>])"
 rebind(mut wrapped, second_ptr)
 assert voidptr(pointer(wrapped)) == voidptr(second_ptr)
 assert pair_first(pointer(wrapped)) == 7
 assert pair_first(pointer(copies[0])) == 11
 mut nested := [[Node(21), Node(22)]!, [Node(23), Node(24)]!]!
 nested_ptr := unsafe { &nested }
 container := Nested(nested_ptr)
 nested_view := container as &[2][2]Node
 assert voidptr(nested_view) == voidptr(nested_ptr)
 unsafe { (*nested_view)[1][0] = Node(25) }
 assert (nested[1][0] as int) == 25
 assert container.str().contains("25")
 mut qualified := [model.Node(31), model.Node(32)]!
 mut other := [model.Node(41), model.Node(42)]!
 qualified_ptr := model.PairPointer(unsafe { &qualified })
 other_ptr := model.PairPointer(unsafe { &other })
 mut alias_owner := model.wrap(qualified_ptr)
 assert voidptr(model.pointer(alias_owner)) == voidptr(qualified_ptr)
 model.rebind(mut alias_owner, other_ptr)
 assert voidptr(model.pointer(alias_owner)) == voidptr(other_ptr)
 unsafe { (*model.pointer(alias_owner))[0] = model.Node(43) }
 assert (other[0] as int) == 43
 println("fixed-array pointer sums ok")
}'
	path := os.join_path(dir, 'main.v')
	os.write_file(path, source)!
	for jobs in ['1', '3'] {
		output := os.join_path(dir, 'main_${jobs}.c')
		// Configure only the child; the surrounding test session keeps its own job count.
		mut command := os.new_process(@VEXE)
		command.set_args(['-nocache', '-o', output, path])
		mut environment := os.environ()
		environment['VJOBS'] = jobs
		command.set_environment(environment)
		command.set_redirect_stdio_merged()
		command.run()
		generated_output := command.stdout_slurp()
		command.wait()
		code := command.code
		command.close()
		assert code == 0, generated_output
		generated := os.read_file(output)!
		assert generated.contains('void* _ptr__2Node;')
		assert generated.contains('__attribute__((may_alias))')
	}
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	if vtest.windows_job_repeats_the_gcc_job() {
		return
	}
	cc := $if windows { 'gcc' } $else { 'clang' }
	mut native_flags := [...sum_fixed_pointer_libc_flags(), ...sum_fixed_pointer_signal_flags()]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			// Clang uses strict aliasing at -O2 without link-time optimization.
			native_flags << ['-no-prod-options', '-cflags', '-O2']
		}
	}
	os.mkdir_all(sum_fixed_pointer_compiler_dir)!
	ownership_compiler := vtest.build_ownership_compiler(@VEXE, sum_fixed_pointer_compiler_dir, cc)!
	mut runs := []thread os.Result{}
	autofree_modes := [false, true]
	for autofree in autofree_modes {
		compiler := if autofree { ownership_compiler } else { @VEXE }
		mut args := [compiler, '-nocache', '-prod', '-cc', cc]
		if autofree { args << ['-gc', 'none', '-autofree'] }
		program := os.join_path(dir, 'mutation_${autofree}' + $if windows { '.exe' } $else { '' })
		args << [...native_flags, '-o', program, 'run', path]
		runs << spawn os.exec(args)
	}
	for i, result in runs.wait() {
		autofree := autofree_modes[i]
		assert result.exit_code == 0, 'autofree=${autofree}: ${result.output}'
		assert result.output.contains('fixed-array pointer sums ok'), result.output
	}
}

fn write_fixed_array_pointer_probes(dir string, source_dir string, autofree bool) !string {
	os.mkdir_all(dir)!
	os.cp(os.join_path(source_dir, 'owning_slot_guard.h'), os.join_path(dir, 'owning_slot_guard.h'))!
	for name in ['borrowed_slot_rebind', 'owning_sum_replace'] {
		probe_dir := os.join_path(dir, name)
		os.mkdir_all(probe_dir)!
		source := os.read_file(os.join_path(source_dir, '${name}.c.v'))!
		os.write_file(os.join_path(probe_dir, '${name}.c.v'), 'module ${name}\n' +
			source.replace_once('@DIR/owning_slot_guard.h', '@DIR/../owning_slot_guard.h')
				.replace_once('fn main() {', 'pub fn verify() {'))!
	}
	aligned := if autofree {
		os.cp(os.join_path(source_dir, 'aligned_owner.h'), os.join_path(dir, 'aligned_owner.h'))!
		source := os.read_file(os.join_path(source_dir, 'aligned_owner.c.v'))!
		source.replace_once('fn main() {', 'fn verify_aligned() {') + '\n'
	} else {
		''
	}
	aligned_case := if autofree { '\n		"aligned" { verify_aligned() }' } else { '' }
	path := os.join_path(dir, 'main.c.v')
	os.write_file(path, 'import os
import borrowed_slot_rebind
import owning_sum_replace
' + aligned + '
fn main() {
	match os.args[1] {${aligned_case}
		"borrowed" { borrowed_slot_rebind.verify() }
		"replacement" { owning_sum_replace.verify() }
		else { panic("unknown fixed-array ownership probe") }
	}
}
')!
	return path
}

fn test_owned_aligned_fixed_array_sum_drops_elements_once() {
	if vtest.windows_job_repeats_the_gcc_job() {
		return
	}
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'sum_fixed_pointer_owner_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.mkdir_all(sum_fixed_pointer_compiler_dir)!
	compiler := vtest.build_ownership_compiler(@VEXE, sum_fixed_pointer_compiler_dir, cc)!
	source_dir := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'c', 'testdata', 'sumtype_fixed_array_pointer')
	libc_flags := sum_fixed_pointer_libc_flags()
	signal_flags := sum_fixed_pointer_signal_flags()
	for mode in ['autofree', 'ownership'] {
		autofree := mode == 'autofree'
		source := write_fixed_array_pointer_probes(os.join_path(dir, mode), source_dir, autofree)!
		probes := if autofree {
			['aligned', 'borrowed', 'replacement']
		} else {
			['borrowed', 'replacement']
		}
		mut builds := []thread os.Result{}
		mut checks := []thread os.Result{}
		mut programs := []string{}
		prealloc_modes := [false, true]
		for prealloc in prealloc_modes {
			mut args := ['-nocache', '-no-closures', '-gc', 'none', '-${mode}', ...libc_flags]
			if prealloc { args << '-prealloc' }
			program := os.join_path(dir, 'probes_${prealloc}' + $if windows { '.exe' } $else { '' })
			programs << program
			builds << spawn os.exec([compiler, ...args, ...signal_flags, '-cc', cc, '-o', program,
				source])
			checks << spawn os.exec([compiler, ...args, '-check', os.join_path(source_dir,
				'owning_slot_rebind_err.c.v')])
		}
		build_results := builds.wait()
		check_results := checks.wait()
		for i, program in programs {
			prealloc := prealloc_modes[i]
			built := build_results[i]
			assert built.exit_code == 0, '${mode}, prealloc=${prealloc}: ${built.output}'
			// Each probe starts with fresh drop counters even though they share the build.
			for probe in probes {
				result := os.exec([program, probe])
				assert result.exit_code == 0, '${probe}, ${mode}, prealloc=${prealloc}: ${result.output}'
			}
			rejected := check_results[i]
			assert rejected.exit_code != 0, 'implicit owning slot rebind was accepted: ${mode}, prealloc=${prealloc}'
			assert rejected.output.contains('cannot use `SlotOwner`'), rejected.output
			assert rejected.output.contains('in argument 1 to `replace`'), rejected.output
		}
	}
}
