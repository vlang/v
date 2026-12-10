module main

import os

fn translated_libc_compiler() string {
	return os.find_abs_path_of_executable('gcc') or {
		os.find_abs_path_of_executable('cc') or { '' }
	}
}

fn test_translated_bodyless_libc_calls_and_function_values_keep_c_names() {
	cc := translated_libc_compiler()
	if cc == '' {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'translated_libc_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '@[translated]
module main
fn ceil(x f64) f64
fn cos(x f64) f64
fn memcpy(dst voidptr, src voidptr, n uint) voidptr
fn C.fabs(x f64) f64
fn fabs(x f64) f64 { return x + 10.0 }
fn v_ceil(x f64) f64 { return x + 20.0 }
fn main() {
 assert ceil(1.2) == 2.0
 assert cos(0.0) == 1.0
 f := ceil
 assert f(2.1) == 3.0
 assert fabs(2.0) == 12.0
 assert C.fabs(-2.0) == 2.0
 assert v_ceil(2.0) == 22.0
 v_fn := v_ceil
 assert v_fn(3.0) == 23.0
 a := [u8(3), 7]
 mut b := [u8(0), 0]
 unsafe { memcpy(b.data, a.data, uint(a.len)) }
 assert a == b
}
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-cc', cc, 'run', source])
	assert result.exit_code == 0, result.output
}

fn test_translated_bodyless_declaration_preserves_explicit_abi_name() {
	cc := translated_libc_compiler()
	if cc == '' {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'translated_libc_abi_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '@[translated]
module main
@[c: "fabs"]
fn ceil(x f64) f64
fn main() {
 assert ceil(-2.3) == 2.3
 f := ceil
 assert f(-3.2) == 3.2
}
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-cc', cc, 'run', source])
	assert result.exit_code == 0, result.output
}

fn test_translated_declaration_does_not_rename_an_imported_v_definition() {
	cc := translated_libc_compiler()
	if cc == '' {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'translated_libc_import_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'dep'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'translated_libc_import' }")!
	os.write_file(os.join_path(root, 'dep', 'dep.v'), 'module dep
pub fn ceil(x f64) f64 { return x + 10.0 }
')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '@[translated]
module main
import dep
fn ceil(x f64) f64
fn main() {
 assert ceil(1.2) == 2.0
 assert dep.ceil(2.0) == 12.0
 f := dep.ceil
 assert f(3.0) == 13.0
}
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-cc', cc, 'run', source])
	assert result.exit_code == 0, result.output
}
