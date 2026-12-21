module fastc

import os
import v.cmdexec

fn fastc_linux_desktop_build_and_run(root string) string {
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// A generic struct instance named only in an unselected top-level `$if` branch is not
// instantiated: its type argument may not exist for the target, as a kqueue timer type
// does not on Linux.
fn test_fastc_skips_generic_instances_of_unselected_comptime_branches() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_unselected_comptime_instances_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'heap')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'heap', 'heap.v'), 'module heap

pub struct Heap[T] {
pub mut:
	root &T = unsafe { nil }
}

pub fn (mut h Heap[T]) insert(v &T) {
	h.root = unsafe { v }
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'heap', 'timers.v'), 'module heap

\$if fastc_unselected_timer_backend ? {
	pub struct Timer {
		deadline int
	}

	pub struct Loop {
	mut:
		timers Heap[Timer]
	}
} \$else {
	pub struct Loop {
	mut:
		timers Heap[int]
	}
}

pub fn (mut l Loop) add(v &int) int {
	l.timers.insert(v)
	return *l.timers.root
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'module main

import heap

fn main() {
	mut l := heap.Loop{}
	x := 3
	println(l.add(&x))
}
') or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == '3'
}

// Linux builds of Witty use a union for `\$new(T)`, match on `C.errno`, pass warning
// options with `#flag`, and start threads with the older `go` spelling of `spawn`.
fn test_fastc_compiles_linux_desktop_source_forms() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_linux_desktop_source_forms_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

#include <errno.h>
#flag -Wno-unused-parameter

union Request {
mut:
	fd    i32
	bytes u64
}

struct Pool[T] {
mut:
	values []&T
}

fn (mut p Pool[T]) grow() {
	p.values << \$new(T)
}

fn errno_name() string {
	C.errno = 0
	match C.errno {
		0 { return 'none' }
		else { return 'other' }
	}
}

fn idle() {}

fn compute() int {
	return 5
}

fn main() {
	mut p := Pool[Request]{}
	p.grow()
	println(unsafe { p.values[0].bytes })
	println(errno_name())
	go idle()
	t := go compute()
	println(t.wait())
}
") or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == '0\nnone\n5'
}

// vlib uses `nil` without `unsafe` where V accepts it: a function field default, a pointer
// comparison in a condition, and the operand of a pointer cast.
fn test_fastc_accepts_safe_nil_forms_of_vlib() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_safe_nil_forms_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main

type Callback = fn ()

struct Args {
mut:
	f  fn () = nil
	cb Callback = nil
}

fn main() {
	args := &Args{}
	if args != nil {
		println(isnil(args.f) && isnil(args.cb))
	}
	buf := &u8(nil)
	println(buf == nil)
}
') or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == 'true\ntrue'
}

// libxev's Linux backend reads `__offsetof(DynamicLoop, backend)` while a function `backend`
// exists, and guards `if err := result.err {` on a field every result variant declares.
fn test_fastc_offsetof_field_named_like_a_function_and_sum_option_field_guard() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_offsetof_sum_option_guard_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main

struct Outer {
	a       u64
	backend int
}

fn backend() int {
	return 1
}

struct Accepted {
	err ?int
}

struct Closed {
	err ?int
}

type Completion = Accepted | Closed

fn code(c Completion) int {
	if err := c.err {
		return err
	}
	return -1
}

fn propagated(c Completion) ?int {
	return c.err?
}

fn main() {
	println(int(__offsetof(Outer, backend)))
	println(backend())
	println(code(Completion(Accepted{ err: 3 })))
	println(code(Completion(Closed{})))
	println(propagated(Completion(Accepted{ err: 4 })) or { -2 })
	println(propagated(Completion(Closed{})) or { -2 })
}
') or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == '8\n1\n3\n-1\n4\n-2'
}

// Linux sokol builds select sokol_app.h's implementation with `#define SOKOL_APP_IMPL`.
// Only the first C unit keeps it and the include of sokol_v_post.c, so the other units do not
// define sokol's functions again.
fn test_fastc_later_units_drop_implementation_defines() {
	head := '#define SOKOL_GLCORE 1\n#define SOKOL_APP_IMPL\n# define STB_IMAGE_IMPLEMENTATION\n#include "sokol_app.h"\n#define SOKOL_APP_IMPL_INCLUDED_NOTE 1\n#include "/v/vlib/sokol/c/sokol_v_post.h"\n#include "/v/vlib/sokol/c/sokol_v_post.c"\n'
	assert fastc_without_implementation_defines(head) == '#define SOKOL_GLCORE 1\n#include "sokol_app.h"\n#define SOKOL_APP_IMPL_INCLUDED_NOTE 1\n#include "/v/vlib/sokol/c/sokol_v_post.h"\n'
}

// Witty reads its version with `$d('app_version_string', '...')`; `-d name=value` must
// replace the default.
fn test_fastc_comptime_d_uses_define_values() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_comptime_d_values_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

const version = \$d('app_version_string', 'dev')
const count = \$d('count', 3)
const enabled = \$d('enabled', false)
const fallback = \$d('fallback', 'default')

fn main() {
	println(version)
	println(count + 1)
	println(enabled)
	println(fallback)
}
") or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-d',
		'app_version_string=1.3.0-x+abc', '-d', 'count=7', '-d', 'enabled=true', '-o', program,
		root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.output.trim_space() == '1.3.0-x+abc\n8\ntrue\ndefault', run.output
}

// An enum declared `as u8` has the size of a u8 in C too: libxev's io_uring submission
// entries begin with an `opcode IoringOp` byte that the kernel reads.
fn test_fastc_enum_backing_type_sets_its_c_size() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_enum_backing_size_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main

enum Op as u8 {
	nop
	timeout = 11
}

enum Wide as u64 {
	a
	b = 5
}

struct Sqe {
	opcode Op
	flags  u8
	ioprio u16
	fd     i32
}

fn main() {
	println(sizeof(Op))
	println(sizeof(Wide))
	println(sizeof(Sqe))
	s := Sqe{
		opcode: .timeout
		fd:     3
	}
	println(int(s.opcode))
}
') or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == '1\n8\n8\n11'
}

// A local whose address a function stores in a returned struct or returns lives on the heap,
// as in V: Witty's renderer reads such a config after the sender has returned.
fn test_fastc_heap_allocates_locals_whose_address_escapes() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_escaping_locals_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

struct Config {
mut:
	name  string
	value ?int
}

struct Message {
	config &Config = unsafe { nil }
}

fn make(name string) Message {
	mut c := Config{
		name:  name
		value: none
	}
	return Message{
		config: &c
	}
}

fn make_ptr(n int) &Config {
	mut c := Config{
		name: 'p\${n}'
	}
	return &c
}

fn scribble() int {
	mut a := [64]u64{}
	for i in 0 .. 64 {
		a[i] = u64(0xdeadbeef)
	}
	return int(a[3] & 1)
}

fn main() {
	m := make('first')
	p := make_ptr(7)
	_ = scribble()
	println(m.config.name)
	println(m.config.value == none)
	println(p.name)
}
") or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == 'first\ntrue\np7'
}

// Witty encodes keys into a `strings.Builder` passed as `mut io.Writer`. The alias implements
// the interface, and the callee writes to the caller's builder.
fn test_fastc_alias_implements_mut_interface_argument() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_alias_interface_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

import io
import strings

fn put(mut w io.Writer, s string) ! {
	w.write(s.bytes())!
}

fn main() {
	mut b := strings.new_builder(0)
	put(mut b, 'hello') or { panic(err) }
	put(mut b, ' world') or { panic(err) }
	println(b.str())
}
") or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == 'hello world'
}

// Witty keeps its screens in a `map[ScreenKey]&Screen` with `enum ScreenKey as u8`; the map
// hashes and compares the key's one byte.
fn test_fastc_map_keys_of_sized_enums() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_sized_enum_map_keys_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

enum Key as u8 {
	primary
	alternate
}

struct Set {
mut:
	all map[Key]int
}

fn main() {
	mut s := Set{}
	s.all[.primary] = 10
	s.all[.alternate] = 20
	mut m := map[Key]string{}
	m[.alternate] = 'alt'
	println(s.all[.primary] or { -1 })
	println(s.all[Key.alternate] or { -1 })
	println(m[.alternate] or { 'none' })
	println(s.all.len)
}
") or { panic(err) }
	assert fastc_linux_desktop_build_and_run(root) == '10\n20\nalt\n2'
}
