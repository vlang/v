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
fn signed_128(s string, i i128) u8 { return s[i] }
fn unsigned_128(s string, i u128) u8 { return s[i] }
fn direct_string_index(s string, i int) u8 { return unsafe { s[i] } }

fn main() {
	_ = direct(&[4]int{})
	_ = aliased(&Row{})
	_ = chained(&Values{})
	_ = nested(&Matrix{})
	_ = signed_index("abc", 1)
	_ = signed_wide("abc", 1)
	_ = unsigned_wide("abc", Wide(1))
	_ = signed_128("abc", 1)
	_ = unsigned_128("abc", 1)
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
		'signed_128':          'return string__at_i128(s, i);'
		'unsigned_128':        'return string__at_u128(s, i);'
		'direct_string_index': 'return (s).str[i];'
	} {
		body := generated.all_after_last('u8 ${name}(').all_after('{').all_before('\n}')
		assert body.contains(expected), '${name}: ${body}'
	}
}

fn test_narrow_string_index_does_not_keep_wide_formatters() {
	os.mkdir_all(index_codegen_root)!
	path := os.join_path(index_codegen_root, 'narrow.v')
	c_path := os.join_path(index_codegen_root, 'narrow.c')
	os.write_file(path, '
fn byte_at(s string, i int) u8 { return s[i] }
fn main() { println(byte_at("abc", 1)) }
')!
	compiler := os.getenv_opt('V3_TEST_UNIT_SHARED_V3') or { @VEXE }
	compiled := os.exec([compiler, '-gc', 'none', '-nocache', '-o', c_path, path])
	assert compiled.exit_code == 0, compiled.output
	generated := os.read_file(c_path)!
	assert generated.contains('string__at(s, i)')
	for name in ['string__at_i128(', 'string__at_u128(', 'u128__str('] {
		assert !generated.contains(name), name
	}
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
