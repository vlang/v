// A concrete `mut` argument for a `mut` interface parameter is boxed in an
// interface header. When the callee does not keep the parameter's address, the
// header lives in the caller's frame; under `-gc none` a heap header leaked (#33855).
import os

interface Counter {
	value() int
mut:
	bump()
}

struct Box {
mut:
	n int
}

fn (b &Box) value() int {
	return b.n
}

fn (mut b Box) bump() {
	b.n++
}

fn bump_twice(mut c Counter) {
	c.bump()
	c.bump()
}

fn forward_bump(mut c Counter) {
	bump_twice(mut c)
}

struct Keeper {
mut:
	kept &Counter = unsafe { nil }
}

fn (mut k Keeper) keep(mut c Counter) {
	k.kept = c
}

@[noinline]
fn overwrite_stack(seed int) int {
	mut values := [256]int{}
	for i in 0 .. values.len {
		values[i] = seed + i
	}
	return values[7]
}

// Leaky's method keeps its receiver. The interface header passed to `store_via_iface`
// does not outlive the call, but the concrete object it points to does.
struct Registry {
mut:
	last &Leaky = unsafe { nil }
}

struct Leaky {
mut:
	n   int
	reg &Registry
}

fn (mut l Leaky) bump() {
	l.n++
	l.reg.last = l
}

fn store_via_iface(mut c Counter) {
	c.bump()
}

fn forward_store(mut c Counter) {
	store_via_iface(mut c)
}

fn (l &Leaky) value() int {
	return l.n
}

@[noinline]
fn store_local(mut reg Registry, n int) {
	mut l := Leaky{
		n:   n
		reg: reg
	}
	store_via_iface(mut l)
}

@[noinline]
fn forward_local(mut reg Registry, n int) {
	mut l := Leaky{
		n:   n
		reg: reg
	}
	forward_store(mut l)
}

fn test_object_kept_by_a_dispatched_method_still_moves_to_the_heap() {
	mut reg := &Registry{}
	store_local(mut reg, 5)
	assert overwrite_stack(9) == 16
	reg.last.bump()
	assert reg.last.n == 7
	forward_local(mut reg, 40)
	assert overwrite_stack(9) == 16
	reg.last.bump()
	assert reg.last.n == 42
}

fn test_call_scoped_interface_arguments_alias_the_concrete_value() {
	mut b := &Box{}
	for _ in 0 .. 3 {
		bump_twice(mut b)
	}
	forward_bump(mut b)
	mut v := Box{}
	bump_twice(mut v)
	assert b.n == 8
	assert v.n == 2
	t := spawn bump_twice(mut b)
	t.wait()
	assert b.n == 10
}

fn test_retained_interface_argument_outlives_the_call() {
	mut b := &Box{}
	mut k := Keeper{}
	k.keep(mut b)
	assert overwrite_stack(3) == 10
	k.kept.bump()
	assert b.n == 1
	assert k.kept.value() == 1
}

fn test_non_retaining_callee_gets_a_stack_interface_header() {
	root := os.join_path(os.vtmp_dir(), 'mut_iface_arg_box_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'input.v')
	c_path := os.join_path(root, 'output.c')
	os.write_file(path, 'interface Counter {
mut:
	bump()
}
struct Box { mut: n int }
fn (mut b Box) bump() { b.n++ }
struct Keeper { mut: kept &Counter = unsafe { nil } }
fn bump_twice(mut c Counter) {
	c.bump()
	c.bump()
}
fn (mut k Keeper) keep(mut c Counter) { k.kept = c }
struct Registry { mut: last &Leaky = unsafe { nil } }
struct Leaky { mut: n int reg &Registry }
fn (mut l Leaky) bump() {
	l.n++
	l.reg.last = l
}
fn store_via_iface(mut c Counter) { c.bump() }
fn store_local(mut reg Registry) {
	mut l := Leaky{ n: 1, reg: reg }
	store_via_iface(mut l)
}
fn main() {
	mut reg := &Registry{}
	store_local(mut reg)
	mut b := &Box{}
	bump_twice(mut b)
	mut k := Keeper{}
	k.keep(mut b)
	k.kept.bump()
	println(b.n)
}
')!
	shared_v3 := os.getenv('V3_TEST_UNIT_SHARED_V3')
	mut args := if shared_v3 != '' { [shared_v3] } else { [@VEXE] }
	args << ['-gc', 'none', '-o', c_path, path]
	compiled := os.exec(args)
	assert compiled.exit_code == 0, compiled.output
	generated := os.read_file(c_path)!
	scoped_call := generated.all_after('\tbump_twice(').all_before('\n')
	assert scoped_call.contains('&((Counter){'), scoped_call
	assert !scoped_call.contains('memdup'), scoped_call
	retained_call := generated.all_after('\tKeeper__keep(').all_before('\n')
	assert retained_call.contains('memdup'), retained_call
	// The header of a call that dispatches to a method keeping its receiver is still
	// call-scoped, but the local object behind it must be moved to the heap.
	store_body := generated.all_after_last('void store_local(').all_before('\n}')
	assert store_body.contains('main__Leaky* l ='), store_body
	assert store_body.contains('memdup('), store_body
	store_call := store_body.all_after('\tstore_via_iface(').all_before('\n')
	assert store_call.contains('&((Counter){'), store_call
}
