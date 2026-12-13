import os

fn test_generic_maps_reject_struct_keys_before_codegen() {
	root := os.join_path(os.vtmp_dir(), 'generic_map_keys_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut lines := []string{}
	mut calls := []string{}
	mut expected := map[string]string{}
	for key_type in ['Key', 'Alias'] {
		for init in ['map[K]int{}', 'map[K]int{keys[0]: 1}', '{keys[0]: 1}'] {
			for in_comptime_loop in [false, true] {
				i := calls.len
				// The specialization error identifies the struct by name.
				key := 'Key${i}'
				input_type := '${key_type}${i}'
				lines << [
					'struct ${key} { a string; b string }',
					'type Alias${i} = ${key}',
					'fn count_${i}[K](keys []K) int {',
				]
				if in_comptime_loop {
					lines << '\$for field in K.fields {'
				}
				lines << ['mut m := ${init}', 'for key in keys { m[key] = 1 }', 'return m.len']
				if in_comptime_loop {
					lines << ['}', 'return 0']
				}
				lines << '}'
				calls << 'println(count_${i}([${input_type}{a: "x", b: "a"}, ${input_type}{a: "x", b: "b"}]))'
				expected[key] = '${key_type}, ${init}, comptime=${in_comptime_loop}'
			}
		}
	}
	lines << 'fn main() {'
	lines << calls
	lines << '}'
	source := os.join_path(root, 'main.v')
	os.write_file(source, lines.join('\n') + '\n')!
	mut args := [@VEXE, '-cc', 'clang', '-gc', 'none', '-no-retry-compilation', '-no-builtin']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// The Ubuntu shard already selected glibc.
			args << '-glibc'
		}
	}
	// C output exercises generic specialization without linking a test executable.
	output := os.join_path(root, 'out.c')
	args << ['-o', output, source]
	result := os.exec(args)
	assert result.exit_code == 1, result.output
	assert !os.exists(output), result.output
	for key, case_name in expected {
		assert result.output.contains('map key type `${key}` not supported'), '${case_name}: ${result.output}'
	}
}

fn test_inactive_comptime_map_keys_are_not_rejected() {
	assert inactive_struct_map[StructWithoutFields]() == 1
	assert inactive_struct_map[KeyWithoutStringFields]() == 1
	assert inactive_inferred_struct_map([StructWithoutFields{}]) == 1
	assert inactive_inferred_struct_map([KeyWithoutStringFields{ value: 1 }]) == 1
}

struct StructWithoutFields {}

struct KeyWithoutStringFields {
	value int
}

fn inactive_struct_map[K]() int {
	$for field in K.fields {
		$if field.typ is string {
			_ = map[K]int{}
		}
	}
	return 1
}

fn inactive_inferred_struct_map[K](keys []K) int {
	$for field in K.fields {
		$if field.typ is string {
			mut counts := {
				keys[0]: 1
			}
			counts[keys[0]] = 2
			assert counts.len == 1
		}
	}
	return 1
}

fn supported_key_count[K](keys []K) int {
	mut counts := map[K]int{}
	for key in keys { counts[key] = 1 }
	return counts.len
}

fn supported_inferred_key_count[K](keys []K) int {
	mut counts := {
		keys[0]: 1
	}
	for key in keys { counts[key] = 1 }
	return counts.len
}

fn supported_comptime_key_count[K](keys []K) int {
	$for field in KeyWithoutStringFields.fields {
		mut counts := {
			keys[0]: 1
		}
		for key in keys { counts[key] = 1 }
		return counts.len
	}
	return 0
}

enum Color {
	red
	blue
}

type NumberKey = int

fn test_generic_maps_keep_supported_key_types() {
	assert supported_key_count([1, 2]) == 2
	assert supported_key_count(['x', 'y']) == 2
	assert supported_key_count([Color.red, .blue]) == 2
	assert supported_key_count([NumberKey(1), NumberKey(2)]) == 2
	assert supported_key_count([[1, 2]!, [1, 3]!]) == 2
	assert supported_inferred_key_count([1, 2]) == 2
	assert supported_inferred_key_count(['x', 'y']) == 2
	assert supported_inferred_key_count([Color.red, .blue]) == 2
	assert supported_inferred_key_count([NumberKey(1), NumberKey(2)]) == 2
	assert supported_inferred_key_count([[1, 2]!, [1, 3]!]) == 2
	assert supported_comptime_key_count([1, 2]) == 2
	assert supported_comptime_key_count(['x', 'y']) == 2
	assert supported_comptime_key_count([Color.red, .blue]) == 2
	assert supported_comptime_key_count([NumberKey(1), NumberKey(2)]) == 2
	assert supported_comptime_key_count([[1, 2]!, [1, 3]!]) == 2
}
