module types

import os

fn test_quoted_reflection_metadata_does_not_use_generic_parameter() {
	root := os.join_path(os.vtmp_dir(), 'comptime_param_notice_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	literals := ["'T'", '"T"', "r'T'", "'escaped \\'T\\''"]
	mut calls := []string{cap: literals.len}
	for i, literal in literals {
		os.write_file(os.join_path(root, 'quoted_${i}.v'), 'module main
fn check_${i}[T](unused T) {
	\$for field in Probe.fields {
		\$if field.name == ${literal} {
			assert true
		}
	}
}
')!
		calls << 'check_${i}(1)'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
struct Probe { value int }
fn main() { ${calls.join('; ')} }
')!
	for flags in [[]string{}, ['-N']] {
		result := os.exec([@VEXE, ...flags, '-check', root])
		assert (result.exit_code == 0) == (flags.len == 0), result.output
		diagnostics := result.output.split_into_lines().filter(it.contains('unused parameter: `unused`'))
		assert diagnostics.len == literals.len, result.output
		for i, literal in literals {
			assert diagnostics.any(it.contains('quoted_${i}.v:')), '${literal}: ${result.output}'
		}
	}
}

fn test_type_only_reflection_still_uses_generic_parameter() {
	root := os.join_path(os.vtmp_dir(), 'comptime_param_type_use_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'module main
fn assert_function[T](value T) {
	\$if T is \$function { assert true } \$else { assert false }
}
fn assert_not_function[T](value T) {
	\$if T is \$function { assert false } \$else { assert true }
}
fn main() {
	assert_function(fn () {})
	assert_not_function(1)
}
')!
	result := os.exec([@VEXE, '-N', '-check', path])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('unused parameter:'), result.output
}

fn test_other_type_does_not_use_parameter_type() {
	assert !comptime_cond_mentions_type('TT is \$struct', 'T')
	root := os.join_path(os.vtmp_dir(), 'comptime_param_other_type_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, 'module main
struct TT {}
fn check[T](unused T) {
	\$if TT is \$struct { assert true }
}
fn main() { check(1) }
')!
	result := os.exec([@VEXE, '-N', '-check', path])
	assert result.exit_code != 0, result.output
	assert result.output.count('unused parameter: `unused`') == 1, result.output
}
