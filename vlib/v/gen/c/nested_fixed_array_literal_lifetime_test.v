module main

import os
import time

const nested_fixed_literal_source = 'struct Uniforms {
	lights [2][4]f32
}

fn row() [4]f32 {
	return [f32(1.5), 2.5, 3.5, 4.5]!
}

fn sum(a [2][4]f32) f32 {
	return a[0][0] + a[1][3]
}

@[noinline]
fn nested_rows_sum() f32 {
	u := Uniforms{
		lights: [row(), row()]!
	}
	return u.lights[1][3] + sum([row(), row()]!)
}

fn main() {
	assert nested_rows_sum() == 10.5
}
'

const gcc_codegen_root = os.join_path(os.vtmp_dir(),
	'gcc_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(gcc_codegen_root) or {}
}

const literal_storage_source = '@[noinline]
fn sum_pair(first int, second int) int {
 mut sum := 0
 for value in [first, second] { sum += value }
 return sum
}
fn main() { assert sum_pair(12, 30) == 42 }'

const shared_map_autolock_program = 'module main

fn range_bounds(shared m map[string]int) int {
	mut n := 0
	for i in m["start"] .. m["limit"] {
		n += i
	}
	for i in 0 .. m.len {
		n += i
	}
	return n
}

fn select_operands(shared m map[string]int, shared chans map[string]chan int) int {
	ch := chan int{cap: 1}
	select {
		ch <- m["start"] {}
	}
	select {
		chans["c"] <- 5 {}
	}
	mut got := 0
	select {
		x := <-chans["c"] {
			got += x
		}
	}
	select {
		y := <-ch {
			got += y
		}
		m["limit"] * 1000000 {}
	}
	return got
}

fn main() {
	shared m := map[string]int{}
	m["start"] = 1
	m["limit"] = 4
	shared chans := map[string]chan int{}
	chans["c"] = chan int{cap: 1}
	println(range_bounds(shared m))
	println(select_operands(shared m, shared chans))
}
'

fn gcc_fixture_c() !string {
	root := gcc_codegen_root
	output := os.join_path(root, 'output.c')
	if os.is_file(output) {
		return os.read_file(output)!
	}
	input := os.join_path(root, 'sources')
	os.mkdir_all(input)!
	for name, source in {
		'nested': nested_fixed_literal_source
		'loop':   literal_storage_source
		'shared': shared_map_autolock_program
	} {
		os.write_file(os.join_path(input, '${name}.v'),
			source.replace_once('fn main() {', 'fn check_${name}() {'))!
	}
	os.write_file(os.join_path(input, 'main.v'), 'fn main() {
	check_nested()
	check_loop()
	check_shared()
}
')!
	// These assertions inspect GCC-style statement expressions and attributes.
	// The explicit compiler overrides the MSVC flags inherited in Windows CI.
	result := os.exec([@VEXE, '-cc', 'gcc', '-o', output, input])
	if result.exit_code != 0 {
		os.rm(output) or {}
		return error(result.output)
	}
	return os.read_file(output)!
}

// The rows of a fixed-array literal that C initializers cannot express are filled in a
// statement expression. Its value must not be a block-scoped array: that decays to a
// pointer to storage which ends with the block, before the caller copies from it
// (AddressSanitizer: stack-use-after-scope). A struct rvalue's array member stays alive
// until the end of the full expression.
fn test_nested_fixed_array_literal_storage_outlives_its_statement_expression() {
	generated := gcc_fixture_c()!
	mut body := generated
	for {
		body = body.all_after(' nested_rows_sum(')
		if body.all_before('\n').ends_with(') {') || body.len == 0 {
			break
		}
	}
	body = body.all_after('{\n').all_before('\n}')
	assert body.count('struct { float arr[2][4]; } ') == 2, body
	assert body.count('; }).arr') == 2, body
	assert !body.contains('float _t'), body
}

fn test_literal_iteration_uses_fixed_storage() {
	generated := gcc_fixture_c()!
	body := generated.all_after('__attribute__((noinline)) i64 sum_pair(')
		.all_before('\n}')
	assert body.contains('first') && body.contains('second')
	assert !body.contains('new_array')
	assert !body.contains('array_get')
	assert !body.contains('malloc')
}

// shared_map_accesses_outside_locks returns the lines of the C function `name` that access
// the storage of a `shared` map without holding its lock, and the number of accesses.
fn shared_map_accesses_outside_locks(csrc string, name string) ([]string, int) {
	lines := csrc.split_into_lines()
	mut start := -1
	for i, line in lines {
		if line.contains(' ${name}(') && line.ends_with(') {') && !line.starts_with(' ')
			&& !line.starts_with('\t') {
			start = i + 1
			break
		}
	}
	assert start > 0, 'missing C function `${name}`'
	mut depth := 0
	mut accesses := 0
	mut unlocked := []string{}
	for line in lines[start..] {
		if line == '}' {
			break
		}
		if line.contains('sync__RwMutex__rlock(') || line.contains('sync__RwMutex__lock(') {
			depth++
			continue
		}
		if line.contains('sync__RwMutex__runlock(') || line.contains('sync__RwMutex__unlock(') {
			depth--
			continue
		}
		if line.contains('->val') && !line.contains('->mtx') {
			accesses++
			if depth <= 0 {
				unlocked << line.trim_space()
			}
		}
	}
	return unlocked, accesses
}

fn test_shared_map_reads_in_range_bounds_and_select_cases_are_locked() {
	csrc := gcc_fixture_c()!
	range_unlocked, range_accesses := shared_map_accesses_outside_locks(csrc, 'range_bounds')
	assert range_accesses >= 3
	assert range_unlocked == []
	select_unlocked, select_accesses := shared_map_accesses_outside_locks(csrc, 'select_operands')
	assert select_accesses >= 4
	assert select_unlocked == []
	root := gcc_codegen_root
	os.mkdir_all(root)!
	source := os.join_path(root, 'map_runtime.v')
	os.write_file(source, shared_map_autolock_program)!
	suffix := $if windows { '.exe' } $else { '' }
	executable := os.join_path(root, 'program${suffix}')
	mut compiler := [@VEXE]
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			compiler << ['-gc', 'none']
			$if glibc ? {
				compiler << '-glibc'
			}
		}
	}
	build := os.exec([...compiler, '-o', executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['7', '6']
}
