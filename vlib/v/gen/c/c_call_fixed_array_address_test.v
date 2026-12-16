module main

import os
import time

const c_call_fixed_array_source = "import os

struct Buf {
mut:
	data [4]u8
	n    int
}

@[noinline]
fn fill_with_c() u8 {
	mut b := Buf{}
	unsafe { C.memset(&b, 7, sizeof(Buf)) }
	return b.data[1]
}

@[noinline]
fn first_byte(p &Buf) &u8 {
	return &p.data[0]
}

@[noinline]
fn view_with_v() u8 {
	mut b := Buf{}
	b.data[0] = 5
	return *first_byte(&b)
}

fn main() {
	assert fill_with_c() == 7
	assert view_with_v() == 5
	st := os.stat('.') or { panic(err) }
	assert st.mode != 0
	lst := os.lstat('.') or { panic(err) }
	assert lst.mode != 0
}
"

const c_call_fixed_array_root = os.join_path(os.vtmp_dir(),
	'c_call_fixed_array_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(c_call_fixed_array_root) or {}
}

fn generated_body(generated string, signature string) string {
	return generated.all_after('${signature} {\n').all_before('\n}')
}

// A local whose struct holds a fixed array moves to the heap when its address goes to a
// V function, which may keep a view of the array. A C function cannot, so the local stays
// on the stack there, as for other C arguments: os.stat's `C.stat` (with reserved array
// fields) was copied to the heap on every call and leaked under `-gc none`.
fn test_address_of_fixed_array_struct_passed_to_c_stays_on_the_stack() {
	root := c_call_fixed_array_root
	os.mkdir_all(root)!
	source := os.join_path(root, 'probe.v')
	os.write_file(source, c_call_fixed_array_source)!
	output := os.join_path(root, 'probe.c')
	compiled := os.exec([@VEXE, '-gc', 'none', '-o', output, source])
	assert compiled.exit_code == 0, compiled.output
	generated := os.read_file(output)!
	c_body := generated_body(generated, 'u8 fill_with_c(void)')
	assert c_body.contains('main__Buf b = '), c_body
	assert !c_body.contains('memdup('), c_body
	v_body := generated_body(generated, 'u8 view_with_v(void)')
	assert v_body.contains('memdup('), v_body
	stat_body := generated_body(generated, '__v_result_os__Stat os__stat(string path)')
	stat_local := $if windows { 'struct __stat64 s = ' } $else { 'struct stat s = ' }
	assert stat_body.contains(stat_local), stat_body
	assert !stat_body.contains('memdup('), stat_body
	$if !windows {
		lstat_body := generated_body(generated, '__v_result_os__Stat os__lstat(string path)')
		assert lstat_body.contains(stat_local), lstat_body
		assert !lstat_body.contains('memdup('), lstat_body
	}
	exe := os.join_path(root, 'probe')
	built := os.exec([@VEXE, '-gc', 'none', '-o', exe, source])
	assert built.exit_code == 0, built.output
	ran := os.exec([exe])
	assert ran.exit_code == 0, ran.output
}
