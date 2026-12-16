module main

import os

const for_array_direct_access_source = "struct Cell {
	n int
}

@[noinline]
fn sum_values(values []int) int {
	mut total := 0
	for value in values {
		total += value
	}
	return total
}

@[noinline]
fn sum_unsafe(values []int) int {
	mut total := 0
	// Exercise a loop lowered inside an unsafe block.
	unsafe {
		for value in values {
			total += value
		}
	}
	return total
}

@[noinline]
fn double_values(mut values []int) {
	for mut value in values {
		value *= 2
	}
}

@[noinline]
fn sum_indexed_values(values []int) int {
	mut total := 0
	for i, value in values {
		total += (i + 1) * value
	}
	return total
}

@[noinline]
fn double_values_unsafe(mut values []int) {
	unsafe {
		for mut value in values {
			value *= 2
		}
	}
}

@[noinline]
fn first_value_unsafe(values []int) int {
	return unsafe { values[0] }
}

fn make_values() []int {
	return [4, 5, 6]
}

fn sum_call_values() int {
	mut total := 0
	for value in make_values() {
		total += value
	}
	return total
}

fn sum_struct_values(values []Cell) int {
	mut total := 0
	for value in values {
		total += value.n
	}
	return total
}

fn sum_string_lengths(values []string) int {
	mut total := 0
	for value in values {
		total += value.len
	}
	return total
}

fn double_fixed_values(mut values [3]int) {
	for mut value in values {
		value *= 2
	}
}

fn update_fixed_rows(mut rows [][2]int) {
	for mut row in rows {
		row[0] *= 2
		row[1] += 1
	}
}

fn double_reference_values(mut values []int) {
	for mut value in &values {
		unsafe {
			*value *= 2
		}
	}
}

fn double_shared_values(shared values []int) {
	lock values {
		for mut value in values {
			value *= 2
		}
	}
}

fn resize_while_iterating() {
	mut values := [1, 2]
	mut seen := []int{}
	for i, value in values {
		seen << value
		if i == 0 {
			for j in 0 .. 10000 {
				values << j
			}
		}
		if i == 2 {
			values = values[..3]
		}
	}
	assert seen == [1, 2, 0]
	assert values == [1, 2, 0]
}

fn replace_while_iterating() {
	mut values := [1, 2]
	mut seen := []int{}
	for i, value in values {
		seen << value
		if i == 0 {
			values = [7, 8, 9]
		}
	}
	assert seen == [1, 8, 9]
	assert values == [7, 8, 9]
}

fn main() {
	assert sum_values([]int{}) == 0
	assert sum_unsafe([1, 2, 3]) == 6
	assert sum_values([1, 2, 3, 4]) == 10
	assert sum_indexed_values([1, 2, 3, 4]) == 30
	assert first_value_unsafe([9, 8]) == 9
	mut values := [1, 2, 3]
	double_values(mut values)
	assert values == [2, 4, 6]
	double_values_unsafe(mut values)
	assert values == [4, 8, 12]
	double_reference_values(mut values)
	assert values == [8, 16, 24]
	mut fixed_values := [1, 2, 3]!
	double_fixed_values(mut fixed_values)
	assert fixed_values == [2, 4, 6]!
	mut fixed_rows := [[1, 2]!, [3, 4]!]
	update_fixed_rows(mut fixed_rows)
	assert fixed_rows == [[2, 3]!, [6, 5]!]
	shared shared_values := [1, 2, 3]
	double_shared_values(shared shared_values)
	rlock shared_values {
		assert shared_values[0] == 2
		assert shared_values[1] == 4
		assert shared_values[2] == 6
	}
	assert sum_call_values() == 15
	assert sum_struct_values([Cell{3}, Cell{9}]) == 12
	assert sum_string_lengths(['a', 'bc', 'def']) == 6
	resize_while_iterating()
	replace_while_iterating()
}
"

fn for_array_direct_access_body(generated string, name string) string {
	mut rest := generated
	for {
		marker := ' ${name}('
		start := rest.index(marker) or { panic('missing C definition for ${name}') }
		rest = rest[start + marker.len..]
		signature := rest.all_before('\n')
		if signature.ends_with(') {') {
			break
		}
	}
	return rest.all_after('{\n').all_before('\n}')
}

fn test_array_for_in_uses_direct_current_storage() {
	root := os.join_path(os.vtmp_dir(), 'for_array_direct_access_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	c_output := os.join_path(root, 'main.c')
	executable := os.join_path(root, 'main' + if os.user_os() == 'windows' { '.exe' } else { '' })
	os.write_file(path, for_array_direct_access_source)!
	c_result := os.exec([@VEXE, '-cc', 'gcc', '-o', c_output, path])
	assert c_result.exit_code == 0, c_result.output
	generated := os.read_file(c_output)!
	for name in ['sum_values', 'sum_unsafe', 'sum_indexed_values', 'double_values',
		'double_values_unsafe'] {
		body := for_array_direct_access_body(generated, name)
		assert body.contains('.data'), '${name}:\n${body}'
		assert !body.contains('array_get'), '${name}:\n${body}'
	}
	forced_output := os.join_path(root, 'forced.c')
	forced_result := os.exec([@VEXE, '-cc', 'gcc', '-force-bounds-checking', '-o', forced_output,
		path])
	assert forced_result.exit_code == 0, forced_result.output
	forced := os.read_file(forced_output)!
	for name in ['sum_values', 'sum_unsafe', 'sum_indexed_values', 'double_values',
		'double_values_unsafe'] {
		body := for_array_direct_access_body(forced, name)
		assert body.contains('array_get'), '${name}:\n${body}'
	}
	unsafe_index_body := for_array_direct_access_body(forced, 'first_value_unsafe')
	assert !unsafe_index_body.contains('array_get'), unsafe_index_body
	run_result := os.exec([@VEXE, '-cc', 'gcc', '-o', executable, path])
	assert run_result.exit_code == 0, run_result.output
	result := os.exec([executable])
	assert result.exit_code == 0, result.output
	forced_executable := os.join_path(root, 'forced' + if os.user_os() == 'windows' {
		'.exe'
	} else {
		''
	})
	forced_run_result := os.exec([@VEXE, '-cc', 'gcc', '-force-bounds-checking', '-o',
		forced_executable, path])
	assert forced_run_result.exit_code == 0, forced_run_result.output
	forced_run := os.exec([forced_executable])
	assert forced_run.exit_code == 0, forced_run.output
}
