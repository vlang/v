// vtest ownership
import os

const sorted_default_fixture_main = r"@[has_globals]
module main

import defaults

__global (
	global_original = [6, 4, 5]
	global_sorted   = global_source().sorted()
	imported_sorted = defaults.source().sorted()
	shared_name     = 'global'.clone()
)

struct Row {
	name string
	vals []int
}

fn (r Row) total() int {
	return r.name.len + r.vals.len
}

// The struct literal borrows the global string, so the call result is not fresh.
fn mixed_global_row() Row {
	return Row{
		name: shared_name
		vals: [1, 2, 3]
	}
}

fn row_length(row Row) int {
	return row.name.len
}

fn global_source() []int {
	return global_original
}

struct Defaults {
	ascending []int = global_source().sorted()
}

fn fresh_values() []int {
	return [2, 1]
}

fn local_fresh() []int {
	mut values := [2, 1]
	return values
}

fn append_fresh() []int {
	mut values := []int{}
	values << 2
	values << 1
	return values
}

fn main() {
	assert global_sorted == [4, 5, 6]
	assert imported_sorted == [1, 2, 3]
	assert global_original == [6, 4, 5]
	assert defaults.original() == [3, 1, 2]
	local := global_source().sorted()
	assert local == [4, 5, 6]
	assert global_original == [6, 4, 5]
	default_value := Defaults{}
	assert default_value.ascending == [4, 5, 6]
	assert global_original == [6, 4, 5]
	imported := defaults.Values{}
	assert imported.ascending == [1, 2, 3]
	assert defaults.original() == [3, 1, 2]
	fresh := fresh_values().sorted()
	assert fresh == [1, 2]
	local_values := local_fresh().sorted()
	assert local_values == [1, 2]
	appended := append_fresh().sorted()
	assert appended == [1, 2]
	for _ in 0 .. 3 {
		mixed_global_row()
		assert row_length(mixed_global_row()) == 6
		assert mixed_global_row().name.len == 6
		assert mixed_global_row().total() == 9
	}
	assert shared_name == 'global'
	println('ok')
}
"

const sorted_default_fixture_defaults = r"@[has_globals]
module defaults

__global source_values = [3, 1, 2]

pub struct Values {
pub:
	ascending []int = source().sorted()
}

pub fn source() []int {
	return source_values
}

pub fn original() []int {
	return source_values
}
"

fn sorted_default_fixture_vars(code string, call_suffix string) []string {
	mut vars := []string{}
	for line in code.split_into_lines() {
		trimmed := line.trim_space()
		if !trimmed.starts_with('Array ') || !trimmed.contains(' = ')
			|| !trimmed.contains(call_suffix) {
			continue
		}
		name := trimmed.all_after('Array ').all_before(' =')
		if name.len > 0 && name !in vars {
			vars << name
		}
	}
	return vars
}

struct SortedDefaultBuild {
	program   string
	compiled  os.Result
	generated os.Result
}

fn build_sorted_default_fixture(root string, source string, flags []string) SortedDefaultBuild {
	tag := flags.join('_').replace('-', '')
	program := os.join_path(root, 'main_${tag}')
	args := [@VEXE, '-nocache', '-gc', 'none', ...flags, '-o']
	compiled := os.exec([...args, program, source])
	generated := os.exec([...args, '${program}.c', source])
	return SortedDefaultBuild{program, compiled, generated}
}

fn test_ownership_borrowed_call_receivers_are_not_dropped_and_fresh_results_are() {
	root := os.join_path(os.vtmp_dir(), 'ownership_sorted_default_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'defaults')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, sorted_default_fixture_main) or { panic(err) }
	os.write_file(os.join_path(root, 'defaults', 'defaults.v'), sorted_default_fixture_defaults) or {
		panic(err)
	}
	modes := [['-ownership'], ['-ownership', '-no-parallel'], ['-autofree'],
		['-ownership', '-autofree']]
	mut jobs := []thread SortedDefaultBuild{}
	for flags in modes {
		jobs << spawn build_sorted_default_fixture(root, source, flags)
	}
	for i, build in jobs.wait() {
		flags := modes[i]
		assert build.compiled.exit_code == 0, '${flags}: ${build.compiled.output}'
		run := os.exec([build.program])
		assert run.exit_code == 0, '${flags}: ${run.output}'
		assert run.output.trim_space() == 'ok', '${flags}: ${run.output}'
		assert build.generated.exit_code == 0, '${flags}: ${build.generated.output}'
		code := os.read_file('${build.program}.c')!
		compact := code.replace('\t', '').replace(' ', '').replace('\n', '')
		mut borrowed := sorted_default_fixture_vars(code, 'global_source();')
		borrowed << sorted_default_fixture_vars(code, 'defaults__source();')
		assert borrowed.len > 0, '${flags}: ${code}'
		for name in borrowed {
			assert compact.contains('array__clone(&${name})'), '${flags} ${name}: ${code}'
			assert !compact.contains('array__free(&(${name}))'), '${flags} ${name}: ${code}'
		}
		for call_suffix in ['fresh_values();', 'local_fresh();', 'append_fresh();'] {
			fresh := sorted_default_fixture_vars(code, call_suffix)
			assert fresh.len > 0, '${flags} ${call_suffix}: ${code}'
			for name in fresh {
				assert compact.contains('array__free(&(${name}))'), '${flags} ${name}: ${code}'
			}
		}
	}
}
