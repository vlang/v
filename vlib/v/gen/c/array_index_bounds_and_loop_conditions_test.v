module main

import os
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
	for name in ['mut_local_sum', 'mut_param_sum', 'other_array_sum', 'shifted_index_sum',
		'sibling_mut_sum', 'header_address_sum'] {
		body := range_len_index_body(generated, name)
		assert body.contains('array_get'), '${name}:\n${body}'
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
