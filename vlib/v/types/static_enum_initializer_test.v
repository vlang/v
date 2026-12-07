module main

import os

fn static_enum_fixture_compiler_args() []string {
	mut args := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-d', 'glibc']
		}
	}
	return args
}

fn test_static_enum_initializers_keep_values_and_storage() {
	root := os.join_path(os.vtmp_dir(), 'static_enum_initializers_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'values'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'static_enum_initializers' }")!
	os.write_file(os.join_path(root, 'values', 'values.v'), 'module values
pub enum State { waiting ready }
pub type StateAlias = State
')!
	compiler := static_enum_fixture_compiler_args()
	for translated in [false, true] {
		file_attribute := if translated { '@[translated]\n' } else { '' }
		fn_attribute := if translated { '' } else { '@[unsafe]\n' }
		os.write_file(os.join_path(root, 'main.v'), '${file_attribute}module main
import values as data

enum Phase { waiting ready }
type PhaseAlias = Phase

${fn_attribute}fn next_phase() Phase {
	mut static current := Phase.waiting
	old := current
	current = Phase.ready
	return old
}

${fn_attribute}fn alias_phase() i32 {
	static current := PhaseAlias.ready
	return i32(current)
}

${fn_attribute}fn imported_phase() i32 {
	static current := data.State.ready
	return i32(current)
}

${fn_attribute}fn imported_alias_phase() i32 {
	static current := data.StateAlias.waiting
	return i32(current)
}

fn main() {
	unsafe {
		assert next_phase() == Phase.waiting
		assert next_phase() == Phase.ready
		assert alias_phase() == 1
		assert imported_phase() == 1
		assert imported_alias_phase() == 0
	}
}
')!
		result := os.exec([...compiler, '-gc', 'none', 'run', root])
		assert result.exit_code == 0, 'translated=${translated}: ${result.output}'
	}
}

fn test_static_enum_initializers_reject_runtime_selectors_and_missing_members() {
	root := os.join_path(os.vtmp_dir(), 'static_enum_invalid_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	expressions := ['holder.phase', 'get_holder().phase', 'Phase.missing']
	compiler := static_enum_fixture_compiler_args()
	for translated in [false, true] {
		file_attribute := if translated { '@[translated]\n' } else { '' }
		fn_attribute := if translated { '' } else { '@[unsafe]\n' }
		mut calls := []string{cap: expressions.len}
		for i, expression in expressions {
			os.write_file(os.join_path(root, 'case_${i}.v'), '${file_attribute}module main
${fn_attribute}fn check_${i}() {
	holder := get_holder()
	static current := ${expression}
	_ = holder
	_ = current
}
')!
			calls << 'check_${i}()'
		}
		os.write_file(os.join_path(root, 'main.v'), '${file_attribute}module main
enum Phase { waiting ready }
struct Holder { phase Phase }
fn get_holder() Holder { return Holder{phase: .ready} }
fn main() { unsafe { ${calls.join('; ')} } }
')!
		result := os.exec([...compiler, '-check', root])
		assert result.exit_code != 0, 'translated=${translated}: ${result.output}'
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
		for i, expression in expressions {
			message := if expression == 'Phase.missing' {
				'unknown enum field `missing`'
			} else {
				'static variable with non-constant value'
			}
			assert diagnostics.any(it.contains('case_${i}.v:') && it.contains(message)), 'translated=${translated}, ${expression}: ${result.output}'
		}
	}
}
