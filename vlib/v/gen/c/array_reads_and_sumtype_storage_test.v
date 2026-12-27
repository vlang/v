module main

import os
import strings
import time
import v.cmdexec

// Compile an ordinary program: test mode retains all array helpers and would
// hide a helper reached only after compile-time method dispatch is expanded.
fn run_array_delete_last_source(name string, source string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'array_delete_last_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, source) or { panic(err) }
	compiled := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-o',
		os.join_path(root, 'program'), path])
	assert compiled.exit_code == 0, compiled.output
	return cmdexec.run(os.join_path(root, 'program'), []string{})
}

fn test_delete_last_helper_reached_through_comptime_method_dispatch() {
	result := run_array_delete_last_source('dispatch', 'struct Model {
mut:
	items []int
}
fn (mut model Model) remove_last() {
	model.items.delete_last()
}
fn dispatch[T](mut model T) {
	$for method in T.methods {
		$if method.typ is fn () {
			model.$method()
		}
	}
}
fn main() {
	mut model := Model{items: [1, 2, 3]}
	data := model.items.data
	cap := model.items.cap
	dispatch(mut model)
	assert model.items == [1, 2]
	assert model.items.data == data
	assert model.items.cap == cap
	view := unsafe { model.items[..] }
	dispatch(mut model)
	assert model.items == [1]
	assert view == [1, 2]
	assert model.items.data != data
	dispatch(mut model)
	assert model.items.len == 0
	model.items << 4
	assert model.items == [4]
}
')
	assert result.exit_code == 0, result.output
}

fn test_delete_last_helper_reached_from_generic_mutable_array() {
	result := run_array_delete_last_source('generic', 'struct Model[T] {
mut:
	items []T
}
fn remove_last[T](mut items []T) {
	items.delete_last()
}
fn (mut model Model[T]) remove_last() {
	remove_last(mut model.items)
}
fn dispatch[T](mut model T) {
	$for method in T.methods {
		$if method.typ is fn () {
			model.$method()
		}
	}
}
fn main() {
	mut numbers := Model[int]{items: [1, 2]}
	dispatch(mut numbers)
	assert numbers.items == [1]
	mut words := Model[string]{items: ["first", "last"]}
	dispatch(mut words)
	assert words.items == ["first"]
}
')
	assert result.exit_code == 0, result.output
}

fn test_delete_last_empty_array_still_panics_after_comptime_dispatch() {
	result := run_array_delete_last_source('empty', 'struct Model {
mut:
	items []int
}
fn (mut model Model) remove_last() {
	model.items.delete_last()
}
fn dispatch[T](mut model T) {
	$for method in T.methods {
		$if method.typ is fn () {
			model.$method()
		}
	}
}
fn main() {
	mut model := Model{}
	dispatch(mut model)
	println("after delete_last")
}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('array.delete_last: array is empty'), result.output
	assert !result.output.contains('after delete_last'), result.output
}

const range_len_index_source = "@[noinline]
fn param_sum(a []int) int {
	mut s := 0
	for i in 0 .. a.len {
		s += a[i]
	}
	return s
}

@[noinline]
fn local_tail_sum() int {
	a := [1, 2, 3]
	mut s := 0
	for i in 1 .. a.len {
		for j in 0 .. a.len {
			s += a[i] * a[j]
		}
	}
	return s
}

@[noinline]
fn string_count(s string) int {
	mut n := 0
	for i in 0 .. s.len {
		if s[i] == `x` {
			n++
		}
	}
	return n
}

@[noinline]
fn mut_local_sum() int {
	mut a := [1, 2, 3]
	mut s := 0
	for i in 0 .. a.len {
		s += a[i]
	}
	a << s
	return a.len
}

@[noinline]
fn mut_param_sum(mut a []int) int {
	mut s := 0
	for i in 0 .. a.len {
		s += a[i]
	}
	return s
}

@[noinline]
fn other_array_sum(a []int, b []int) int {
	mut s := 0
	for i in 0 .. a.len {
		s += b[i]
	}
	return s
}

@[noinline]
fn shifted_index_sum(a []int) int {
	mut s := 0
	for i in 0 .. a.len {
		s += a[i + 1]
	}
	return s
}

@[noinline]
fn sibling_mut_sum(c bool) int {
	if c {
		a := [9]
		println(a)
	}
	mut a := [1, 2, 3]
	mut s := 0
	for i in 0 .. a.len {
		s += a[i]
	}
	a << s
	return s
}

@[noinline]
fn header_address_sum(a []int) int {
	mut s := 0
	for i in 0 .. a.len {
		len_ptr := &a.len
		s += a[i] + unsafe { *len_ptr }
	}
	return s
}

fn main() {
	mut a := [1, 2, 3]
	println(param_sum(a))
	println(local_tail_sum())
	println(string_count('axbxx'))
	println(mut_local_sum())
	println(mut_param_sum(mut a))
	println(other_array_sum(a, a))
	println(shifted_index_sum([1, 2]))
	println(sibling_mut_sum(true))
	println(header_address_sum(a))
}
"

// range_len_index_body returns the body of the C definition of `name`, skipping its prototype.
fn range_len_index_body(generated string, name string) string {
	mut rest := generated
	for {
		rest = rest.all_after(' ${name}(')
		signature := rest.all_before('\n')
		if signature.ends_with(') {') || rest.len == 0 {
			break
		}
	}
	return rest.all_after('{\n').all_before('\n}')
}

fn test_range_len_loop_indexes_skip_proven_bounds_checks() {
	path := os.join_path(os.vtmp_dir(), 'range_len_index_${os.getpid()}.v')
	output := path + '.c'
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
	}
	os.write_file(path, range_len_index_source)!
	result := os.exec([@VEXE, '-o', output, path])
	assert result.exit_code == 0, result.output
	generated := os.read_file(output)!
	for name in ['param_sum', 'local_tail_sum'] {
		body := range_len_index_body(generated, name)
		assert body.contains('.data'), '${name}:\n${body}'
		assert !body.contains('array_get'), '${name}:\n${body}'
	}
	string_body := range_len_index_body(generated, 'string_count')
	assert string_body.contains('.str['), string_body
	assert !string_body.contains('string__at'), string_body
	// The array can change, or the index is not the loop variable of its length.
	for name in ['other_array_sum', 'shifted_index_sum', 'header_address_sum'] {
		body := range_len_index_body(generated, name)
		assert body.contains('array_get'), '${name}:\n${body}'
	}
	// Mutable bindings whose loop body runs no calls are proven too: nothing can
	// resize the array between the loop condition and the read. sibling_mut_sum
	// qualifies as well: its call is before the loop, not in the loop body.
	// (Mutable parameters arrive as pointers, so their spelling is `->data`,
	// not `.data`; only the helper's absence is asserted here.)
	for name in ['mut_local_sum', 'mut_param_sum', 'sibling_mut_sum'] {
		body := range_len_index_body(generated, name)
		assert !body.contains('array_get'), '${name}:\n${body}'
	}
}

fn test_force_bounds_checking_keeps_range_len_loop_checks() {
	path := os.join_path(os.vtmp_dir(), 'range_len_index_forced_${os.getpid()}.v')
	output := path + '.c'
	defer {
		os.rm(path) or {}
		os.rm(output) or {}
	}
	os.write_file(path, range_len_index_source)!
	result := os.exec([@VEXE, '-force-bounds-checking', '-o', output, path])
	assert result.exit_code == 0, result.output
	generated := os.read_file(output)!
	assert range_len_index_body(generated, 'param_sum').contains('array_get')
	assert range_len_index_body(generated, 'string_count').contains('string__at')
}

fn test_lambda_shadowing_and_string_indexes_keep_bounds_checks() {
	root := os.join_path(os.vtmp_dir(), 'checked_index_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	output := os.join_path(root, 'program' + if os.user_os() == 'windows' { '.exe' } else { '' })
	os.write_file(path, "import os

fn array_map_index(a []int) {
	for i in 0 .. a.len {
		println([a.len].map(|i| a[i]))
	}
}

fn array_filter_index(a []int) {
	for i in 0 .. a.len {
		println([a.len].filter(|i| a[i] > 0))
	}
}

fn array_map_base(a []int) {
	for i in 0 .. a.len {
		println([[]int{}].map(|a| a[i]))
	}
}

fn array_filter_base(a []int) {
	for i in 0 .. a.len {
		println([[]int{}].filter(|a| a[i] > 0))
	}
}

fn string_map_index(s string) {
	for i in 0 .. s.len {
		println([s.len].map(|i| s[i]))
	}
}

fn string_filter_index(s string) {
	for i in 0 .. s.len {
		println([s.len].filter(|i| s[i] > 0))
	}
}

fn string_map_base(s string) {
	for i in 0 .. s.len {
		println([''].map(|s| s[i]))
	}
}

fn string_filter_base(s string) {
	for i in 0 .. s.len {
		println([''].filter(|s| s[i] > 0))
	}
}

fn main() {
	s := 'abc'
	match os.args[1] {
		'array_map_index' { array_map_index([41]) }
		'array_filter_index' { array_filter_index([41]) }
		'array_map_base' { array_map_base([41]) }
		'array_filter_base' { array_filter_base([41]) }
		'string_map_index' { string_map_index('x') }
		'string_filter_index' { string_filter_index('x') }
		'string_map_base' { string_map_base('x') }
		'string_filter_base' { string_filter_base('x') }
		'past_end' { println(s[int(3)]) }
		'negative' { println(s[int(-1)]) }
		'wide_signed' { println(s[i64(4294967296)]) }
		'wide_unsigned' { println(s[u64(18446744073709551615)]) }
		else { panic('unknown case') }
	}
	println('missing bounds check')
}
")!
	mut flags := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// The probes check the bounds error and exit status.
			flags << ['-d', 'no_backtrace']
			$if glibc ? {
				flags << '-glibc'
			}
		}
	}
	// Use MinGW gcc on Windows, where clang usually targets the MSVC ABI.
	cc := $if windows { 'gcc' } $else { 'clang' }
	compiled := os.exec([@VEXE, '-cc', cc, '-gc', 'none', '-no-retry-compilation', ...flags, '-o',
		output, path])
	assert compiled.exit_code == 0, compiled.output
	for kind in ['array', 'string'] {
		panic_text := if kind == 'array' {
			'array.get: index out of range'
		} else {
			'string index out of range'
		}
		for method in ['map', 'filter'] {
			for binding in ['index', 'base'] {
				name := '${kind}_${method}_${binding}'
				result := os.exec([output, name])
				assert result.exit_code != 0, '${name}: ${result.output}'
				assert result.output.contains(panic_text), '${name}: ${result.output}'
				assert !result.output.contains('missing bounds check'), '${name}: ${result.output}'
			}
		}
	}
	for name in ['past_end', 'negative', 'wide_signed', 'wide_unsigned'] {
		result := os.exec([output, name])
		assert result.exit_code != 0, '${name}: ${result.output}'
		assert result.output.contains('string index out of range'), '${name}: ${result.output}'
		assert !result.output.contains('missing bounds check'), '${name}: ${result.output}'
	}
}

fn test_string_index_without_bounds_checking() {
	root := os.join_path(os.vtmp_dir(), 'unchecked_string_index_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { s := "abc"; i := 3; assert s[i] == 0 }')!
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	mut compiler := [@VEXE, '-cc', cc, '-gc', 'none', '-no-retry-compilation']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			compiler << '-glibc'
		}
	}
	result := os.exec([...compiler, '-no-bounds-checking', 'run', source])
	assert result.exit_code == 0, result.output
}

fn test_tcc_loop_conditions_preserve_short_circuit_break_continue_and_post_steps() ! {
	if !os.is_file(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) { return }
	root := os.join_path(os.vtmp_dir(), 'tcc loop conditions ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct LoopState {\nmut:\n calls int\n}\nfn step(mut state LoopState) ?int { state.calls++; if state.calls == 3 { return none }; return state.calls }\nfn accept(n int) bool { return n < 5 }\nfn main() {\n mut state := LoopState{}\n mut sum := 0\n for state.calls < 5 && accept(step(mut state) or { break }) { sum += state.calls }\n assert sum == 3 && state.calls == 3\n state = LoopState{}; sum = 0\n for state.calls < 5 && accept(step(mut state) or { continue }) { sum += state.calls }\n assert sum == 7 && state.calls == 5\n state = LoopState{}; sum = 0\n for i := 0; i < 6 && accept(step(mut state) or { continue }); i++ { sum += i }\n assert sum == 4 && state.calls == 5\n state = LoopState{}\n for state.calls < 0 && accept(step(mut state) or { break }) { assert false }\n assert state.calls == 0\n}\n')!
	mut flags := ['-cc', 'tcc', '-gc', 'none', '-nocache', '-no-retry-compilation']
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			flags << ['-d', 'no_segfault_handler']
		}
	}
	build := cmdexec.run(@VEXE, [...flags, '-o', os.join_path(root, 'program'), 'run', source])
	assert build.exit_code == 0, build.output
}

// The transform lowers `for name in names` to `names[i]` and appends that index
// node after the declarations it generated last: here the closure lifted from
// `helper.run`, whose markers put the module `helper` in front of it. The const
// reference must still resolve in main.v, where it was written, and that must
// not depend on how many threads scan the AST.
fn test_const_array_iterated_after_generated_module_decls_gets_fixed_storage() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_const_fixed_storage_ctx_${os.getpid()}')
	helper_dir := os.join_path(test_dir, 'helper')
	os.mkdir_all(helper_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	os.write_file(os.join_path(test_dir, 'v.mod'), "Module { name: 'const_fixed_storage_ctx' }") or {
		panic(err)
	}
	os.write_file(os.join_path(helper_dir, 'helper.v'), 'module helper

pub fn run() int {
	f := fn (x int) int {
		return x + 1
	}
	return f(1)
}
') or { panic(err) }
	// Enough lowered bodies after the closure that a scan thread starts inside them.
	fn_count := 120
	mut source := strings.new_builder(40_000)
	source.writeln("module main\n\nimport helper\n\nconst names = ['a', 'bb', 'ccc']\n")
	for i in 0 .. fn_count {
		source.writeln('fn count_${i}(k int) string {
	mut n := ${i}
	for name in names {
		n += name.len * k
	}
	s := "v\${n} \${k} \${n + k} \${n * 2} \${k - 1}"
	return s + "\${s.len}" + "\${n}x\${k}"
}
')
	}
	source.writeln('fn main() {\n\tprintln(helper.run())\n\tmut total := 0')
	for i in 0 .. fn_count {
		source.writeln('\ttotal += count_${i}(${i}).len')
	}
	source.writeln('\tprintln(total)\n}')
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, source.str()) or { panic(err) }
	worker_counts := ['1', '2', '8']
	mut builds := []thread os.Result{}
	for jobs in worker_counts {
		binary := os.join_path(test_dir, 'main_${jobs}')
		// The executable build retains C for the eight-worker storage check.
		mut args := ['-nocache']
		if jobs == '8' {
			$if linux {
				if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc',
					'sanitize-memory-clang'] {
					args << ['-gc', 'none']
					$if glibc ? {
						args << '-glibc'
					}
				}
			}
			args << ['-b', 'c', '-o', binary, 'run', v_file]
		} else {
			args << ['-o', '${binary}.c', v_file]
		}
		builds << spawn cmdexec.run_in_merged_with_env(@VEXE, args, test_dir, {
			'VJOBS': jobs
		})
	}
	for i, built in builds.wait() {
		jobs := worker_counts[i]
		c_file := os.join_path(test_dir, 'main_${jobs}.c')
		assert built.exit_code == 0, 'VJOBS=${jobs}: ${built.output}'
		if jobs == '8' {
			assert built.output.trim_space().split_into_lines() == ['2', '3139'], built.output
		}
		code := os.read_file(c_file) or { panic(err) }
		assert code.contains('const string main__names[3] = '), 'VJOBS=${jobs}: `names` lost its fixed storage'
		assert !code.contains('Array main__names;'), 'VJOBS=${jobs}'
		assert code.contains('main__names[v_fixed_index('), 'VJOBS=${jobs}'
	}
}

// Bulk operations share a const reference between their lowered `.data` and
// `.len` selectors. The length use must not hide the array header that data needs.
fn test_const_array_bulk_operations_keep_dynamic_storage() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_const_array_header_storage_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, 'module main

const append_names = ["append_a", "append_b"]
const prepend_names = ["prepend_a", "prepend_b"]
const insert_names = ["insert_a", "insert_b"]
const index_only_names = ["fixed_a", "fixed_b"]

fn main() {
	assert append_names[0] == "append_a"
	mut appended := ["before"]
	appended << append_names
	assert appended == ["before", "append_a", "append_b"]

	assert prepend_names[0] == "prepend_a"
	mut prepended := ["after"]
	prepended.prepend(prepend_names)
	assert prepended == ["prepend_a", "prepend_b", "after"]

	assert insert_names[0] == "insert_a"
	mut inserted := ["before", "after"]
	inserted.insert(1, insert_names)
	assert inserted == ["before", "insert_a", "insert_b", "after"]

	assert index_only_names[0] == "fixed_a"
	assert index_only_names.len == 2
}
') or { panic(err) }
	worker_counts := ['1', '8']
	mut builds := []thread os.Result{}
	for jobs in worker_counts {
		binary := os.join_path(test_dir, 'main_${jobs}')
		mut args := ['-nocache', '-gc', 'none']
		if jobs == '8' {
			$if linux && glibc ? {
				if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
					args << '-glibc'
				}
			}
			// Selecting the backend retains the C used by the executable build.
			args << ['-b', 'c', '-o', binary, 'run', v_file]
		} else {
			args << ['-o', '${binary}.c', v_file]
		}
		builds << spawn cmdexec.run_in_merged_with_env(@VEXE, args, test_dir, {
			'VJOBS': jobs
		})
	}
	for i, built in builds.wait() {
		jobs := worker_counts[i]
		c_file := os.join_path(test_dir, 'main_${jobs}.c')
		assert built.exit_code == 0, 'VJOBS=${jobs}: ${built.output}'
		code := os.read_file(c_file) or { panic(err) }
		for name in ['append_names', 'prepend_names', 'insert_names'] {
			assert code.contains('Array main__${name};'), 'VJOBS=${jobs}: `${name}` lost its array header'
			assert !code.contains('const string main__${name}[2]'), 'VJOBS=${jobs}: `${name}` has fixed storage'
		}
		assert code.contains('const string main__index_only_names[2] = '), 'VJOBS=${jobs}: index-only const lost its fixed storage'
	}
}

fn test_profiled_darwin_objects_keep_native_clock_linkage() {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'object_profile_clock_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'clock.v')
	output := os.join_path(root, 'clock.c')
	// Profiling must supply its native timer dependencies without an explicit
	// time import. Generate Darwin C on Linux and macOS hosts that have Clang.
	os.write_file(source, "@[export: 'clock_value']\nfn clock_value() int { return 42 }\n")!
	generated := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-os', 'macos',
		'-is_o', '-profile', os.join_path(root, 'profile'), '-o', output, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(output)!
	// Preserve the emitted native declarations and linkage scopes. Compile this
	// slice against separate native definitions so no Darwin SDK is needed.
	mut declarations := []string{}
	for line in code.split_into_lines() {
		is_clock := (line.starts_with('u64 ') || line.starts_with('i32 ')
			|| line.starts_with('extern ')) && line.ends_with(';')
			&& (line.contains('mach_absolute_time(') || line.contains('mach_timebase_info('))
		if is_clock || line.starts_with('#pragma clang attribute') {
			if line == '#pragma clang attribute pop' {
				declarations << 'u64 read_clock(void) { mach_timebase_info_data_t info; mach_timebase_info(&info); return mach_absolute_time() * info.numer / info.denom; }'
			}
			declarations << line
		}
	}
	selected := declarations.join('\n')
	assert selected.contains('mach_absolute_time(void);'), selected
	assert selected.contains('mach_timebase_info(mach_timebase_info_data_t*);'), selected
	assert selected.contains('#pragma clang attribute push'), selected
	assert selected.contains('#pragma clang attribute pop'), selected
	types := 'typedef unsigned long long u64;\ntypedef int i32;\ntypedef struct { unsigned int numer, denom; } mach_timebase_info_data_t;\n'
	probe := os.join_path(root, 'probe.c')
	os.write_file(probe, types + selected + '\nint main(void) { return read_clock() == 42 ? 0 : 1; }\n')!
	native := os.join_path(root, 'native.c')
	os.write_file(native, types + 'u64 mach_absolute_time(void) { return 21; }\nint mach_timebase_info(mach_timebase_info_data_t* info) { info->numer = 2; info->denom = 1; return 0; }\n')!
	executable := os.join_path(root, 'probe')
	compiled := os.exec([cc, '-std=c99', '-Werror', '-o', executable, probe, native])
	assert compiled.exit_code == 0, compiled.output
	ran := os.exec([executable])
	assert ran.exit_code == 0, ran.output
}

fn test_clang_objects_keep_static_locals_and_private_storage_separate() {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'object_static_locals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	host_source := os.join_path(root, 'host.c')
	os.write_file(host_source, 'extern int first_public, second_public;
extern int first_next(void), second_next(void);
int main(void) {
    if (first_public != 7 || second_public != 7) return 1;
    first_public = 19;
    second_public = 23;
    if (first_next() != 208) return 2;
    if (first_next() != 211) return 3;
    if (second_next() != 212) return 4;
    if (first_next() != 214) return 5;
    if (second_next() != 215) return 6;
    return 0;
}
')!
	host_object := os.join_path(root, 'host.o')
	mut commands := [[cc, '-c', host_source, '-o', host_object]]
	mut object_pairs := [][]string{}
	profiles := [false, true]
	for profile in profiles {
		dir := os.join_path(root, 'profile_${profile}')
		os.mkdir_all(dir)!
		mut objects := []string{}
		for name in ['first', 'second'] {
			source := os.join_path(dir, '${name}.v')
			os.write_file(source, "@[translated]
module main

__global private_bias = i32(3)

@[export: '${name}_public']
__global exported_value = i32(7)

const private_message = 'four'
const private_values = [i32(7), i32(11)]!
const private_runtime = seed()

fn seed() i32 {
	return 31
}

fn bump() i32 {
	mut static state := i32(10)
	state++
	return state
}

fn other_bump() i32 {
	mut static state := i32(100)
	state++
	return state
}

fn lazy_bump() i32 {
	mut static state := [i32(31)]
	state[0]++
	return state[0]
}

@[export: '${name}_next']
fn next() i32 {
	// Without autofree helpers, IError.free can be the first use of the
	// sentinels. Both objects need their own internally linked definitions.
	e := error('probe')
	unsafe { e.free() }
	return bump() + other_bump() + lazy_bump() + private_bias + exported_value +
		i32(private_message.len) + private_values[0] + private_runtime
}
")!
			object := os.join_path(dir, '${name}.o')
			mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-cc', cc,
				'-o', object]
			if profile {
				args << ['-profile', os.join_path(dir, '${name}.profile')]
			}
			args << source
			commands << args
			objects << object
		}
		object_pairs << objects
	}
	// Each compilation has its own output. Both links need the shared host object.
	mut builds := []thread os.Result{}
	for args in commands {
		builds << spawn os.exec(args)
	}
	for compiled in builds.wait() {
		assert compiled.exit_code == 0, compiled.output
	}
	mut all_objects := []string{cap: 4}
	for i, profile in profiles {
		dir := os.join_path(root, 'profile_${profile}')
		objects := object_pairs[i]
		all_objects << objects
		executable := os.join_path(dir, 'host')
		linked := os.exec([cc, '-o', executable, host_object, objects[0], objects[1], '-lm', '-lpthread'])
		assert linked.exit_code == 0, 'profile=${profile}: ${linked.output}'
		run := os.exec([executable])
		assert run.exit_code == 0, 'profile=${profile}: ${run.output}'
	}
	symbols := os.exec(['nm', '-g', ...all_objects])
	assert symbols.exit_code == 0, symbols.output
	for line in symbols.output.split_into_lines() {
		fields := line.fields()
		if fields.len == 0 {
			continue
		}
		symbol := fields.last().trim_left('_')
		assert symbol !in ['private_bias', 'private_message', 'private_values', 'private_runtime',
			'seed', 'bump', 'other_bump', 'lazy_bump', 'next', 'builtin__none__',
			'builtin__error_sentinel'], symbols.output
	}
}

fn test_clang_autofree_objects_declare_drop_helpers_with_object_linkage() {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'object_drop_helpers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'entries.v')
	os.write_file(source, "module main

struct Entry {
	name string
	tags []string
}

@[export: 'entry_total']
fn entry_total() int {
	mut entries := [Entry{
		name: 'first'.clone()
		tags: ['a'.clone(), 'b'.clone()]
	}]
	entries << Entry{
		name: 'second'.clone()
	}
	mut total := 0
	for entry in entries {
		total += entry.name.len + entry.tags.len
	}
	return total
}
")!
	base_args := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-autofree', '-is_o']
	// The type block forward-declares autofree's element drop helper and the IError
	// sentinels before the object's helper and storage definitions. Clang rejects a
	// definition whose internal_linkage is missing from the first declaration.
	object := os.join_path(root, 'entries.o')
	compiled := os.exec([...base_args, '-cc', cc, '-o', object, source])
	assert compiled.exit_code == 0, compiled.output
	host_source := os.join_path(root, 'host.c')
	os.write_file(host_source, 'extern int entry_total(void);
int main(void) { return entry_total() == 13 ? 0 : 1; }
')!
	executable := os.join_path(root, 'host')
	linked := os.exec([cc, '-o', executable, host_source, object, '-lm', '-lpthread'])
	assert linked.exit_code == 0, linked.output
	ran := os.exec([executable])
	assert ran.exit_code == 0, ran.output
	// Keep the program on the forward-declared helper path, inside the linkage scope.
	c_output := os.join_path(root, 'entries.c')
	generated := os.exec([...base_args, '-o', c_output, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_output)!
	prototype := 'static void __v_ownership_drop_Entry(main__Entry* _value);'
	helpers := code.split_into_lines().filter(it.starts_with('static void __v_ownership_drop_'))
	assert code.contains(prototype), helpers.str()
	scope := code.all_before(prototype).all_after_last('#pragma clang attribute ')
	assert scope.starts_with('push('), scope.all_before('\n')
}

fn sumtype_runtime_compiler(flags ...string) []string {
	mut args := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
		if '-nocache' in flags && job == 'sanitize-address-clang-without-gc' {
			args << ['-d', 'no_segfault_handler']
		}
	}
	args << flags
	return args
}

fn test_sumtype_rejects_infinite_layout_and_mutable_variant_conversion() {
	root := os.join_path(os.vtmp_dir(), 'sumtype_invalid_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for name, source in {
		'recursive.v':       'type DirectTree = int | DirectBranch
struct DirectBranch { child DirectTree }
'
		'recursive_array.v': 'type ArrayTree = int | ArrayBranch
struct ArrayBranch { children [2]ArrayTree }
'
		'mutable_variant.v': 'struct MutableItem {}
type MutableValue = int | MutableItem
fn update(mut value MutableValue) {}
fn exercise_mutable_variant() {
	mut item := MutableItem{}
	update(mut item)
}
'
		'array_element.v':   'struct ArrayItem {}
type ArrayValue = int | ArrayItem
struct Holder { values []&ArrayValue }
fn exercise_array_element() {
	holder := Holder{values: [&ArrayItem{}]}
	println(holder.values.len)
}
'
		'main.v':            'fn main() {
	exercise_mutable_variant()
	exercise_array_element()
}
'
	} {
		os.write_file(os.join_path(root, name), source)!
	}
	result := os.exec([@VEXE, '-nocolor', '-check', root])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines()
	for name, message in {
		'recursive.v':       'cannot be defined recursively'
		'recursive_array.v': 'cannot be defined recursively'
		'mutable_variant.v': 'sum type reference requires'
		'array_element.v':   'invalid array element'
	} {
		assert diagnostics.any(it.contains('${name}:') && it.contains('error:')
			&& it.contains(message)), result.output
	}
}

fn test_sumtype_reference_field_keeps_qualified_storage() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_reference_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'model'))!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'v.mod'), "Module { name: 'sum_reference' }")!
	model := 'module model
pub type Value = int | string
pub struct Entry {
pub:
 typ &Value
}
pub fn keep(typ &Value) Entry { return Entry{typ: typ} }'
	program := 'import model
fn main() {
 value := model.Value(42)
 entry := model.keep(&value)
 assert voidptr(entry.typ) == voidptr(&value)
 assert *entry.typ == value
}'
	os.write_file(os.join_path(dir, 'model', 'model.v'), model)!
	path := os.join_path(dir, 'main.v')
	os.write_file(path, program)!
	result := os.exec([...sumtype_runtime_compiler(), 'run', path])
	assert result.exit_code == 0, result.output
}

fn sumtype_test_function_body(generated string, name string) string {
	for line in generated.split_into_lines() {
		if line.contains('${name}(') && line.ends_with(' {') {
			return generated.all_after(line).all_before('\n}')
		}
	}
	assert false, 'missing generated function ${name}'
	return ''
}

fn test_sumtype_pointer_variants_keep_references_and_escaping_local_storage() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_pointer_storage_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	binary := os.join_path(dir, 'main')
	source := '@[aligned: 64]
struct Payload { mut: value int }
type PointerPayload = int | &Payload
@[noinline]
fn from_local() PointerPayload {
 local := Payload{value: 17}
 return PointerPayload(&local)
}
@[noinline]
fn from_mut(mut value Payload) PointerPayload { return PointerPayload(&value) }
fn borrow(value &Payload) &Payload { return value }
@[noinline]
fn from_borrowed(value &Payload) PointerPayload { return PointerPayload(borrow(value)) }
fn main() {
 local := from_local()
 if local is &Payload {
  assert local.value == 17
  assert uint(local) % 64 == 0
 } else { assert false }
 mut original := Payload{value: 23}
 reference := from_mut(mut original)
 original.value = 99
 if reference is &Payload {
  assert voidptr(reference) == voidptr(&original)
  assert reference.value == 99
  assert uint(reference) % 64 == 0
 } else { assert false }
 borrowed := from_borrowed(&original)
 original.value = 101
 if borrowed is &Payload {
  assert borrowed.value == 101
 } else { assert false }
}'
	os.write_file(path, source)!
	// An explicit C backend retains the translation unit used for the executable.
	run := os.exec([...sumtype_runtime_compiler('-nocache'), '-b', 'c', '-o', binary, 'run', path])
	assert run.exit_code == 0, run.output
	generated := os.read_file('${binary}.c')!
	local := sumtype_test_function_body(generated, 'from_local')
	assert local.contains('v_aligned_memdup('), local
	assert local.contains(', 64)') || local.contains('V_ALIGNOF('), local
	for name in ['from_mut', 'from_borrowed'] {
		body := sumtype_test_function_body(generated, name)
		assert !body.contains('memdup'), body
		assert !body.contains('._pointer_variant_is_owned = true'), body
	}
}

fn test_sumtype_zero_reassignment_keeps_scalar_variant() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_zero_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, 'struct Item { value int }
type Choice = int | &Item
type WideChoice = i64 | &Item
fn main() {
 mut value := Choice(&Item{value: 1})
 assert value is &Item
 value = Choice(0)
 assert value is int
 assert (value as int) == 0
 value = &Item{value: 2}
 assert value is &Item
 value = 0
 assert value is int
 assert (value as int) == 0
 mut wide := WideChoice(&Item{value: 3})
 assert wide is &Item
 wide = WideChoice(i64(0))
 assert wide is i64
 assert (wide as i64) == 0
 null := Choice(unsafe { &Item(nil) })
 assert null is &Item
 assert voidptr(null as &Item) == unsafe { nil }
}')!
	for flags in [['-nocache'], []string{}] {
		result := os.exec([...sumtype_runtime_compiler(...flags), '-no-closures', 'run', path])
		assert result.exit_code == 0, result.output
	}
}

fn test_sumtype_aggregate_const_uses_runtime_storage() ! {
	root := os.join_path(os.vtmp_dir(), 'sumtype_const_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'main')
	os.write_file(source, 'struct Empty {}
struct Payload { value int }
type Value = Empty | Payload | int
const empty_value = Value(Empty{})
const payload_value = Value(Payload{42})
fn main() {
 assert empty_value is Empty
 assert (payload_value as Payload).value == 42
}')!
	mut args := ['-nocache', '-b', 'c']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	run := cmdexec.run(@VEXE, [...args, '-o', binary, 'run', source])
	assert run.exit_code == 0, run.output
	generated := os.read_file('${binary}.c')!
	assert generated.contains('Value main__empty_value;')
	assert generated.contains('Value main__payload_value;')
	assert !generated.contains('const Value main__empty_value = ')
	assert !generated.contains('const Value main__payload_value = ')
}

fn test_sumtype_borrowed_reference_conditionals_preserve_identity() {
	dir := os.join_path(os.vtmp_dir(), 'sumtype_reference_conditional_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, "struct ConditionalRefLeaf {
    value int
}

struct ConditionalRefWrapper {
    target &ConditionalRefSum
}

type ConditionalRefSum = ConditionalRefLeaf | ConditionalRefWrapper

@[noinline]
fn conditional_choose_reference(flag bool, left &ConditionalRefSum, right &ConditionalRefSum) &ConditionalRefSum {
    return if flag { left } else { right }
}

@[noinline]
fn conditional_local_reference(typ &ConditionalRefSum) &ConditionalRefSum {
    clean := if typ is ConditionalRefWrapper { typ.target } else { typ }
    return clean
}

fn conditional_identity(value &ConditionalRefSum) &ConditionalRefSum {
    return value
}

@[noinline]
fn conditional_forward_reference(typ &ConditionalRefSum) &ConditionalRefSum {
    if typ is ConditionalRefWrapper {
        return conditional_identity(typ.target)
    }
    return conditional_identity(typ)
}

@[noinline]
fn conditional_block_reference(flag bool, left &ConditionalRefSum, right &ConditionalRefSum) &ConditionalRefSum {
    clean := if flag {
        assert left is ConditionalRefLeaf
        left
    } else {
        assert right is ConditionalRefLeaf
        right
    }
    return clean
}

@[noinline]
fn conditional_nested_reference(index int, first &ConditionalRefSum, second &ConditionalRefSum, third &ConditionalRefSum) &ConditionalRefSum {
    return if index == 0 { first } else if index == 1 { second } else { third }
}

@[noinline]
fn conditional_explicit_value_control(typ &ConditionalRefSum) ConditionalRefSum {
    return if typ is ConditionalRefWrapper { *typ.target } else { *typ }
}

fn conditional_ref_value(typ &ConditionalRefSum) int {
    if typ is ConditionalRefLeaf {
        return typ.value
    }
    return -1
}

fn main() {
    mut first := ConditionalRefSum(ConditionalRefLeaf{value: 41})
    second := ConditionalRefSum(ConditionalRefLeaf{value: 73})
    third := ConditionalRefSum(ConditionalRefLeaf{value: 89})
    wrapper := ConditionalRefSum(ConditionalRefWrapper{target: &first})
    assert voidptr(conditional_choose_reference(true, &first, &second)) == voidptr(&first)
    assert voidptr(conditional_choose_reference(false, &first, &second)) == voidptr(&second)
    assert voidptr(conditional_local_reference(&first)) == voidptr(&first)
    assert voidptr(conditional_local_reference(&wrapper)) == voidptr(&first)
    assert voidptr(conditional_forward_reference(&first)) == voidptr(&first)
    assert voidptr(conditional_forward_reference(&wrapper)) == voidptr(&first)
    assert voidptr(conditional_block_reference(true, &first, &second)) == voidptr(&first)
    assert voidptr(conditional_block_reference(false, &first, &second)) == voidptr(&second)
    assert voidptr(conditional_nested_reference(0, &first, &second, &third)) == voidptr(&first)
    assert voidptr(conditional_nested_reference(1, &first, &second, &third)) == voidptr(&second)
    assert voidptr(conditional_nested_reference(2, &first, &second, &third)) == voidptr(&third)
    selected := conditional_local_reference(&wrapper)
    copied := conditional_explicit_value_control(&wrapper)
    first = ConditionalRefSum(ConditionalRefLeaf{value: 97})
    assert conditional_ref_value(selected) == 97
    assert conditional_ref_value(conditional_forward_reference(&wrapper)) == 97
    assert conditional_ref_value(&copied) == 41
    assert conditional_ref_value(conditional_choose_reference(false, &first, &second)) == 73
    println('borrowed-reference conditionals ok')
}
")!
	mut args := [@VEXE, '-nocache']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	result := os.exec([...args, 'run', path])
	assert result.exit_code == 0, result.output
	assert result.output.contains('borrowed-reference conditionals ok'), result.output
}

const race_read_codegen_root = os.join_path(os.vtmp_dir(),
	'race_read_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(race_read_codegen_root) or {}
}

const race_array_read_probe = 'struct Cell {
mut:
	values []int
}
struct Counter {
mut:
	value int
}
fn first(values []int) int { return values[0] }
fn copy_values(mut dst []int, cell &Cell) { copy(mut dst, cell.values) }
fn read_value(cell &Cell) int { return first(cell.values) }
fn read_element(cell &Cell) int { return cell.values[0] }
fn next_index(mut calls Counter) int { calls.value++; return 0 }
fn read_indexed(values [][]int, mut calls Counter) int {
	return first(values[next_index(mut calls)])
}
type Values = []int
fn read_alias(values Values) int { return first(values) }
fn read_reference(values &[]int) int { return first(*values) }
fn read_slice(cell &Cell) []int { return cell.values[1..2] }
fn read_gated_slice(cell &Cell) []int { return cell.values#[1..20] }
fn read_slice_from_start(cell &Cell) []int { return cell.values[..1] }
fn read_slice_to_end(cell &Cell) []int { return cell.values[1..] }
fn read_slice_all(cell &Cell) []int { return cell.values[..] }
fn read_slice_alias(values Values) []int { return values[0..1] }
fn read_slice_reference(values &[]int) []int { return (*values)[0..1] }
fn read_slice_pointer(values &[]int) []int { return values[0..1] }
fn read_slice_indexed(values [][]int, mut calls Counter) []int {
	return values[next_index(mut calls)][1..2]
}
type OverloadedLists = [][]int
type OverloadedFixedLists = [1][]int
fn (values OverloadedLists) [] (index int) []int { return [42] }
fn (values OverloadedFixedLists) [] (index int) []int { return [43] }
fn read_overloaded(values OverloadedLists, mut calls Counter) int {
	return first(values[next_index(mut calls)])
}
fn read_fixed_overloaded(values OverloadedFixedLists, mut calls Counter) int {
	return first(values[next_index(mut calls)])
}
fn returned_values() []int { return [6] }
fn read_temporary() int { return first(returned_values()) }
fn returned_cell() Cell { return Cell{values: [7]} }
fn read_temporary_selector() int { return first(returned_cell().values) }
fn read_slice_temporary() []int { return returned_values()[0..1] }
fn read_slice_temporary_selector() []int { return returned_cell().values[0..1] }
fn read_slice_fixed(values [2]int) []int { return values[1..2] }
fn change_values(mut values []int) { values[0] = 9 }
fn forward_mut(mut cell Cell) { change_values(mut cell.values) }
fn pointer_len(values &[]int) int { return values.len }
fn forward_pointer(values &[]int) int { return pointer_len(values) }
fn fixed_first(values [2]int) int { return values[0] }
fn forward_fixed(values [2]int) int { return fixed_first(values) }
fn main() {
	cell := Cell{values: [2, 3]}
	mut dst := []int{len: 2}
	copy_values(mut dst, &cell)
	assert dst == [2, 3]
	assert read_value(&cell) == 2
	assert read_element(&cell) == 2
	mut calls := Counter{}
	assert read_indexed([[4]], mut calls) == 4
	assert calls.value == 1
	assert read_alias(Values([5])) == 5
	assert read_reference(&cell.values) == 2
	assert read_slice(&cell) == [3]
	assert read_gated_slice(&cell) == [3]
	assert read_slice_from_start(&cell) == [2]
	assert read_slice_to_end(&cell) == [3]
	assert read_slice_all(&cell) == [2, 3]
	assert read_slice_alias(Values([5])) == [5]
	assert read_slice_reference(&cell.values) == [2]
	assert read_slice_pointer(&cell.values) == [2]
	mut slice_calls := Counter{}
	assert read_slice_indexed([[4, 5]], mut slice_calls) == [5]
	assert slice_calls.value == 1
	mut overloaded_calls := Counter{}
	assert read_overloaded(OverloadedLists([[0]]), mut overloaded_calls) == 42
	assert overloaded_calls.value == 1
	mut fixed_calls := Counter{}
	assert read_fixed_overloaded(OverloadedFixedLists([[0]]!), mut fixed_calls) == 43
	assert fixed_calls.value == 1
	assert read_temporary() == 6
	assert read_temporary_selector() == 7
	assert read_slice_temporary() == [6]
	assert read_slice_temporary_selector() == [7]
	assert read_slice_fixed([8, 9]!) == [9]
	mut changed := Cell{values: [1]}
	forward_mut(mut changed)
	assert changed.values == [9]
	assert forward_pointer(&cell.values) == 2
	assert forward_fixed([8, 9]!) == 8
}
'

const race_string_read_probe = 'const constant_string = "hello"
struct Cell {
mut:
	value string
}
struct Counter {
mut:
	value int
}
fn read_concat(cell &Cell) string { return cell.value + "!" }
fn read_compare(cell &Cell, other string) bool { return cell.value == other }
fn read_slice(cell &Cell) string { return cell.value[1..3] }
fn next_index(mut calls Counter) int { calls.value++; return 0 }
fn read_indexed(values []string, mut calls Counter) string {
	return values[next_index(mut calls)] + "!"
}
type LabelList = []string
type FixedLabels = [1]string
type PlainLabels = []string
fn (values LabelList) [] (index int) string { return "overloaded" }
fn (values FixedLabels) [] (index int) string { return "fixed" }
fn read_overloaded(values LabelList, mut calls Counter) string {
	return values[next_index(mut calls)] + "!"
}
fn read_fixed_overloaded(values FixedLabels, mut calls Counter) string {
	return values[next_index(mut calls)] + "!"
}
fn read_alias(values PlainLabels) string { return values[0] + "!" }
fn returned_string() string { return "hello" }
fn read_temporary() string { return returned_string() + "!" }
fn returned_cell() Cell { return Cell{value: "hello"} }
fn read_temporary_selector() string { return returned_cell().value + "!" }
fn read_map(values map[string]string) string { return values["key"] + "!" }
fn next_key(mut calls Counter) string { calls.value++; return "key" }
fn read_indexed_map(values map[string]string, mut calls Counter) string {
	return values[next_key(mut calls)] + "!"
}
fn read_const() string { return constant_string + "!" }
fn read_optional(value ?string) string { return (value or { "fallback" }) + "!" }
fn read_reference(value &string) string { return *value + "!" }
fn replace_value(mut cell Cell) { cell.value = "world" }
fn forward_mut(mut cell Cell) { replace_value(mut cell) }
fn main() {
	cell := Cell{value: "hello"}
	assert read_concat(&cell) == "hello!"
	assert read_compare(&cell, "hello")
	assert read_slice(&cell) == "el"
	mut calls := Counter{}
	assert read_indexed(["hello"], mut calls) == "hello!"
	assert calls.value == 1
	mut overloaded_calls := Counter{}
	assert read_overloaded(LabelList(["ignored"]), mut overloaded_calls) == "overloaded!"
	assert overloaded_calls.value == 1
	mut fixed_calls := Counter{}
	assert read_fixed_overloaded(FixedLabels(["ignored"]!), mut fixed_calls) == "fixed!"
	assert fixed_calls.value == 1
	assert read_alias(PlainLabels(["hello"])) == "hello!"
	assert read_temporary() == "hello!"
	assert read_temporary_selector() == "hello!"
	assert read_map({"key": "hello"}) == "hello!"
	assert read_map(map[string]string{}) == "!"
	mut key_calls := Counter{}
	assert read_indexed_map({"key": "hello"}, mut key_calls) == "hello!"
	assert key_calls.value == 1
	assert read_const() == "hello!"
	assert read_optional("hello") == "hello!"
	assert read_optional(none) == "fallback!"
	plain := "hello"
	assert read_reference(&plain) == "hello!"
	mut value := Cell{value: "hello"}
	forward_mut(mut value)
	assert value.value == "world"
}
'

fn race_read_codegen(race bool) !string {
	root := race_read_codegen_root
	normal := os.join_path(root, 'normal.c')
	instrumented := os.join_path(root, 'race.c')
	output := if race { instrumented } else { normal }
	if os.is_file(normal) && os.is_file(instrumented) {
		return os.read_file(output)!
	}
	sources := os.join_path(root, 'sources')
	for name, probe in {
		'race_arrays':  race_array_read_probe
		'race_strings': race_string_read_probe
	} {
		folder := os.join_path(sources, name)
		os.mkdir_all(folder)!
		os.write_file(os.join_path(folder, '${name}.v'), 'module ${name}\n' +
			probe.replace_once('fn main() {', 'pub fn check() {'))!
	}
	os.write_file(os.join_path(sources, 'main.v'), 'import race_arrays
import race_strings
fn main() {
	race_arrays.check()
	race_strings.check()
}
')!
	// Both tests inspect both variants. Finish writing the shared sources before either build.
	plain := spawn check_race_read_codegen(sources, normal, false)
	traced := check_race_read_codegen(sources, instrumented, true)
	results := [plain.wait(), traced]
	for result in results {
		if result.exit_code != 0 {
			os.rm(normal) or {}
			os.rm(instrumented) or {}
			return error(result.output)
		}
	}
	return os.read_file(output)!
}

fn check_race_read_codegen(sources string, output string, race bool) os.Result {
	mut flags := ['-nocache', '-cc', 'cc', '-no-retry-compilation', '-o', output]
	if race { flags << '-race' }
	generated := cmdexec.run(@VEXE, [...flags, sources])
	if generated.exit_code != 0 {
		return generated
	}
	// Lowered map lookups can expose actual storage. Overloaded indexes and selectors
	// on call results produce C rvalues whose addresses must not be taken.
	return cmdexec.run('cc', ['-std=gnu11', '-w', '-fsyntax-only', output])
}

fn test_race_array_value_reads_preserve_arguments() ! {
	$if !(linux || macos || freebsd || netbsd) {
		return
	}
	for race in [false, true] {
		output := race_read_codegen(race)!
		for name in ['copy_values', 'read_value', 'read_element', 'read_indexed', 'read_alias',
			'read_reference'] {
			body := race_read_function_body(output, 'race_arrays', name)
			assert body.contains('__tsan_read_range((void*)') == race, '${name}: ${body}'
			if race && name in ['copy_values', 'read_value', 'read_element'] {
				assert body.contains('&(cell->values)'), body
			}
		}
		for name in ['read_slice', 'read_gated_slice', 'read_slice_from_start', 'read_slice_to_end',
			'read_slice_all', 'read_slice_alias', 'read_slice_reference', 'read_slice_indexed'] {
			body := race_read_function_body(output, 'race_arrays', name)
			helper := if name == 'read_gated_slice' { 'array__slice_ni' } else { 'array_slice' }
			// The sliced header must be annotated, not just the outer array in an index.
			assert body.contains('${helper}(({ const Array* ') == race, '${name}: ${body}'
			if race && name in ['read_slice', 'read_gated_slice', 'read_slice_from_start',
				'read_slice_to_end', 'read_slice_all'] {
				assert body.contains('&(cell->values)'), body
			}
		}
		for name in ['read_indexed', 'read_overloaded', 'read_fixed_overloaded', 'read_slice_indexed'] {
			body := race_read_function_body(output, 'race_arrays', name)
			assert body.count('next_index(') == 1, body
		}
		for name in ['read_temporary', 'read_temporary_selector', 'forward_mut', 'forward_pointer',
			'forward_fixed', 'read_slice_temporary', 'read_slice_temporary_selector', 'read_slice_fixed'] {
			body := race_read_function_body(output, 'race_arrays', name)
			assert !body.contains('__tsan_read_range((void*)'), '${name}: ${body}'
		}
	}
	// Verify the values and forwarding without requiring a ThreadSanitizer runtime.
	root := race_read_codegen_root
	os.mkdir_all(root)!
	source := os.join_path(root, 'array_runtime.v')
	os.write_file(source, race_array_read_probe)!
	mut args := ['-nocache', '-cc', 'cc', '-no-retry-compilation']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	ran := cmdexec.run(@VEXE, [...args, 'run', source])
	assert ran.exit_code == 0, ran.output
}

fn test_race_string_operations_read_the_original_header_once() ! {
	$if !(linux || macos || freebsd || netbsd) {
		return
	}
	for race in [false, true] {
		output := race_read_codegen(race)!
		for name in ['read_concat', 'read_compare', 'read_slice', 'read_indexed', 'read_alias'] {
			body := race_read_function_body(output, 'race_strings', name)
			assert body.contains('__tsan_read_range((void*)') == race, '${name}: ${body}'
			assert body.contains('const string* ') == race, '${name}: ${body}'
			if race && name in ['read_concat', 'read_compare', 'read_slice'] {
				assert body.replace('\t', '').contains('&(cell->value)'), body
			}
		}
		indexed := race_read_function_body(output, 'race_strings', 'read_indexed')
		assert indexed.count('next_index(') == 1, indexed
		indexed_map := race_read_function_body(output, 'race_strings', 'read_indexed_map')
		assert indexed_map.count('next_key(') == 1, indexed_map
		for name in ['read_overloaded', 'read_fixed_overloaded'] {
			body := race_read_function_body(output, 'race_strings', name)
			// The dynamic-array receiver is read by value; the returned string is
			// a temporary, so only the receiver may have a header-read annotation.
			expected_reads := if race && name == 'read_overloaded' { 1 } else { 0 }
			assert body.count('__tsan_read_range((void*)') == expected_reads, '${name}: ${body}'
			assert body.contains('const Array* ') == (expected_reads == 1), '${name}: ${body}'
			assert !body.contains('const string* '), '${name}: ${body}'
			assert body.count('next_index(') == 1, body
		}
		for name in ['read_temporary', 'read_temporary_selector', 'forward_mut'] {
			body := race_read_function_body(output, 'race_strings', name)
			assert !body.contains('__tsan_read_range((void*)'), '${name}: ${body}'
		}
	}
}

fn race_read_function_body(source string, module_name string, name string) string {
	lines := source.split_into_lines()
	for i, line in lines {
		if line.ends_with(' {') && line.all_before('(').all_after_last(' ') == '${module_name}__${name}' {
			return lines[i + 1..].join('\n').all_before('\n}')
		}
	}
	panic('missing generated function ${module_name}.${name}')
}
