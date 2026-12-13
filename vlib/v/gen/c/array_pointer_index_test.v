module main

import os
import time

const index_codegen_root = os.join_path(os.vtmp_dir(),
	'index_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(index_codegen_root) or {}
}

fn array_pointer_index_test_body(generated string, name string) string {
	for line in generated.split_into_lines() {
		if line.contains(' ${name}(') && line.ends_with(' {') {
			return generated.all_after(line).all_before('\n}')
		}
	}
	panic('missing generated function ${name}')
}

fn index_codegen() !string {
	root := index_codegen_root
	os.mkdir_all(root)!
	path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	if os.is_file(c_path) {
		return os.read_file(c_path)!
	}
	os.write_file(path, '
type Row = [4]int
type Values = Row
type Matrix = [2]Row
fn direct(value &[4]int) int { return unsafe { value[3] } }
fn aliased(value &Row) int { return unsafe { value[3] } }
fn chained(value &Values) int { return unsafe { value[0][3] } }
fn nested(value &Matrix) int { return unsafe { value[1][3] } }

type Wide = u64
fn signed_index(s string, i int) u8 { return s[i] }
fn signed_wide(s string, i i64) u8 { return s[i] }
fn unsigned_wide(s string, i Wide) u8 { return s[i] }
fn direct_string_index(s string, i int) u8 { return unsafe { s[i] } }

fn main() {
	_ = direct(&[4]int{})
	_ = aliased(&Row{})
	_ = chained(&Values{})
	_ = nested(&Matrix{})
	_ = signed_index("abc", 1)
	_ = signed_wide("abc", 1)
	_ = unsigned_wide("abc", Wide(1))
	_ = direct_string_index("abc", 1)
}
')!
	// V1-hosted unit tests get a shared V3 compiler from their runner.
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	mut args := if shared_v3 != '' { [shared_v3] } else { [@VEXE] }
	args << ['-gc', 'none', '-o', c_path, path]
	compiled := os.exec(args)
	if compiled.exit_code != 0 {
		os.rm(c_path) or {}
	}
	assert compiled.exit_code == 0, compiled.output
	return os.read_file(c_path)!
}

fn test_fixed_array_pointer_indexing_preserves_alias_indirection_and_nested_rows() {
	generated := index_codegen()!
	direct := array_pointer_index_test_body(generated, 'direct')
	assert direct.contains('return (*value)[3];'), direct
	aliased := array_pointer_index_test_body(generated, 'aliased')
	assert aliased.contains('return (*value)[3];'), aliased
	chained := array_pointer_index_test_body(generated, 'chained')
	assert chained.contains('return (value)[0][3];'), chained
	assert !chained.contains('(*value)'), chained
	nested := array_pointer_index_test_body(generated, 'nested')
	assert nested.contains('return ((*value)[1])[3];'), nested
}

fn test_string_indexes_use_checked_helpers_without_narrowing() {
	generated := index_codegen()!
	for name, expected in {
		'signed_index':        'return string__at(s, i);'
		'signed_wide':         'return string__at_i64(s, i);'
		'unsigned_wide':       'return string__at_u64(s, i);'
		'direct_string_index': 'return (s).str[i];'
	} {
		body := generated.all_after_last('u8 ${name}(').all_after('{').all_before('\n}')
		assert body.contains(expected), '${name}: ${body}'
	}
}
