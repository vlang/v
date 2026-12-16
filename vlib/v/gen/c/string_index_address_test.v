module main

import os

fn test_string_index_addresses_keep_signed_and_wide_bounds_checks() {
	root := os.join_path(os.vtmp_dir(), 'string_index_address_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	output := os.join_path(root, 'program')
	os.write_file(path, '
import os
fn unsafe_address(s string, i int) &u8 { return unsafe { &s[i] } }
fn unsafe_wide_address(s string, i u128) &u8 { return unsafe { &s[i] } }
fn signed_address(s string, i int) &u8 { return &s[i] }
fn wide_signed_address(s string, i i64) &u8 { return &s[i] }
fn wide_unsigned_address(s string, i u64) &u8 { return &s[i] }
fn signed_128_address(s string, i i128) &u8 { return &s[i] }
fn unsigned_128_address(s string, i u128) &u8 { return &s[i] }
fn main() {
	s := "abc"
	match os.args[1] {
		"unsafe" { println(*unsafe_address(s, s.len)) }
		"unsafe_wide" { println(*unsafe_wide_address(s, (u128(1) << 64) + 1)) }
		"negative" { println(*signed_address(s, -1)) }
		"past_end" { println(*signed_address(s, s.len)) }
		"wide_signed" { println(*wide_signed_address(s, i64(1) << 32)) }
		"wide_unsigned" { println(*wide_unsigned_address(s, u64(1) << 32)) }
		"signed_128" { println(*signed_128_address(s, (i128(1) << 64) + 1)) }
		"unsigned_128" { println(*unsigned_128_address(s, (u128(1) << 64) + 1)) }
		"negative_128" { println(*signed_128_address(s, -(i128(1) << 64) + 1)) }
		else { panic("unknown case") }
	}
	println("missing bounds check")
}
')!
	for flags in [([]string{}), ['-d', 'v3_no_native_int128'], ['-checked-unsafe']] {
		compiled := os.exec([@VEXE, '-gc', 'none', '-d', 'no_backtrace', ...flags, '-o', output,
			path])
		assert compiled.exit_code == 0, compiled.output
		mut cases := ['negative', 'past_end', 'wide_signed', 'wide_unsigned', 'signed_128',
			'unsigned_128', 'negative_128']
		if '-checked-unsafe' in flags {
			cases << ['unsafe', 'unsafe_wide']
		}
		for name in cases {
			result := os.exec([output, name])
			assert result.exit_code != 0, '${name}: ${result.output}'
			assert result.output.contains('string index out of range'), '${name}: ${result.output}'
			assert !result.output.contains('missing bounds check'), '${name}: ${result.output}'
		}
	}
}

fn test_string_index_addresses_with_128_bit_indexes_can_disable_bounds_checks() {
	root := os.join_path(os.vtmp_dir(), 'unchecked_string_index_address_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	output := os.join_path(root, 'program')
	os.write_file(path, '
fn main() {
	s := "abc"
	i := i128(s.len)
	u := u128(s.len)
	p := &s[i]
	q := &s[u]
	assert *p == 0
	assert *q == 0
}
')!
	for flags in [([]string{}), ['-d', 'v3_no_native_int128']] {
		result := os.exec([@VEXE, '-no-bounds-checking', ...flags, '-o', output, 'run', path])
		assert result.exit_code == 0, result.output
	}
}
