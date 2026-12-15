module main

import os

fn check_match_source(name string, source string) os.Result {
	path := os.join_path(os.vtmp_dir(), 'v3_match_const_${name}_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	return os.exec([@VEXE, '-check', path])
}

fn test_const_case_before_an_overlapping_range_is_accepted() {
	result := check_match_source('before_range', 'const lf_char = 0x0A
fn classify(c u32) int {
 return match c {
  lf_char { 1 }
  0...0x1F { 2 }
  else { 3 }
 }
}
fn main() { println(classify(10)) }
')
	assert result.exit_code == 0, result.output
}

fn test_repeated_const_and_overlapping_literal_cases_are_rejected() {
	result := check_match_source('repeated_and_range', 'const lf_char = 0x0A
fn classify_const(c u32) int {
 return match c {
  lf_char { 1 }
  lf_char { 2 }
  else { 3 }
 }
}
fn classify_literal(c u32) int {
 return match c {
  0x0A { 1 }
  0...0x1F { 2 }
  else { 3 }
 }
}
fn main() {
 println(classify_const(10))
 println(classify_literal(10))
}
')
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for case in ['lf_char', '10'] {
		assert diagnostics.any(it.contains('match case `${case}` is handled more than once')), result.output
	}
}
