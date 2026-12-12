module main

import os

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

fn test_string_indexes_use_checked_helpers_without_narrowing() {
	root := os.join_path(os.vtmp_dir(), 'string_bounds_codegen_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'input.v')
	c_path := os.join_path(root, 'output.c')
	os.write_file(path, 'type Wide = u64
fn signed_index(s string, i int) u8 { return s[i] }
fn signed_wide(s string, i i64) u8 { return s[i] }
fn unsigned_wide(s string, i Wide) u8 { return s[i] }
fn direct(s string, i int) u8 { return unsafe { s[i] } }
fn main() {
    _ = signed_index("abc", 1)
    _ = signed_wide("abc", 1)
    _ = unsigned_wide("abc", Wide(1))
    _ = direct("abc", 1)
}
')!
	// V1-hosted unit tests get a shared V3 compiler from their runner.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	mut args := if shared_v3 != '' { [shared_v3] } else { [@VEXE] }
	args << ['-gc', 'none', '-o', c_path, path]
	compiled := os.exec(args)
	assert compiled.exit_code == 0, compiled.output
	generated := os.read_file(c_path)!
	for name, expected in {
		'signed_index':  'return string__at(s, i);'
		'signed_wide':   'return string__at_i64(s, i);'
		'unsigned_wide': 'return string__at_u64(s, i);'
		'direct':        'return (s).str[i];'
	} {
		body := generated.all_after_last('u8 ${name}(').all_after('{').all_before('\n}')
		assert body.contains(expected), '${name}: ${body}'
	}
}

fn test_string_indexes_use_checked_helpers_for_wide_integers() {
	generated := string_bounds_c('fn signed_wide(s string, i i128) u8 { return s[i] }
fn unsigned_wide(s string, i u128) u8 { return s[i] }
fn main() {
    _ = signed_wide("abc", 1)
    _ = unsigned_wide("abc", 1)
}
')!
	assert generated.contains('return string__at_i128(s, i);'), generated
	assert generated.contains('return string__at_u128(s, i);'), generated
}

// The 0.5.2 compatibility compiler (launch_v1 fallback) checks the current
// vlib but has no i128/u128 types: its checker rejects any unguarded builtin
// declaration mentioning them. Files selected only with -d v3_backend stay
// hidden from it, so every other builtin source must avoid 128-bit types.
fn test_string_wide_index_helpers_stay_behind_v3_backend_guard() {
	builtin_dir := os.join_path(@VEXEROOT, 'vlib', 'builtin')
	files := os.ls(builtin_dir) or { panic(err) }
	mut offenders := []string{}
	for name in files {
		if !name.ends_with('.v') || name.ends_with('_test.v') {
			continue
		}
		if name.all_before('.v').contains('_d_') {
			continue
		}
		text := os.read_file(os.join_path(builtin_dir, name)) or { panic(err) }
		if mentions_128bit_type(text) {
			offenders << name
		}
	}
	assert offenders.len == 0, 'builtin sources visible to the compat compiler mention 128-bit types: ${offenders}'
	guarded := os.read_file(os.join_path(builtin_dir, 'string_d_v3_backend.v')) or {
		panic(err)
	}
	assert guarded.contains('fn (s string) at_i128(idx i128) u8')
	assert guarded.contains('fn (s string) at_u128(idx u128) u8')
}

fn mentions_128bit_type(text string) bool {
	for token in ['i128', 'u128'] {
		mut start := 0
		for {
			idx := text.index_after(token, start) or { break }
			before_ok := idx == 0 || (!text[idx - 1].is_alnum() && text[idx - 1] != `_`)
			after_idx := idx + token.len
			after_ok := after_idx >= text.len
				|| (!text[after_idx].is_alnum() && text[after_idx] != `_`)
			if before_ok && after_ok {
				return true
			}
			start = idx + 1
		}
	}
	return false
}

fn string_bounds_c(source string) !string {
	root := os.join_path(os.vtmp_dir(), 'string_bounds_codegen_wide_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'input.v')
	c_path := os.join_path(root, 'output.c')
	os.write_file(path, source)!
	// V1-hosted unit tests get a shared V3 compiler from their runner.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	mut args := if shared_v3 != '' { [shared_v3] } else { [@VEXE] }
	args << ['-gc', 'none', '-o', c_path, path]
	compiled := os.exec(args)
	assert compiled.exit_code == 0, compiled.output
	return os.read_file(c_path)!
}
