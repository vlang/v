import os
import v.tempname

const gmb_root = os.join_path(os.vtmp_dir(), 'v_generic_main_collision_${tempname.unique_token()}')

fn testsuite_begin() {
	os.mkdir(gmb_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(gmb_root) or {}
}

fn gmb_write_file(rel string, source string) {
	path := os.join_path(gmb_root, rel)
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, source) or { panic(err) }
}

// Build both name collisions on first use, including when selecting just one case.
fn gmb_run_project(name string) string {
	bin := os.join_path(gmb_root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		gmb_write_file('v.mod', "Module { name: 'generic_main_base_collision' }\n")
		gmb_write_file('other/other.v', gmb_other)
		gmb_write_file('mid/mid.v', gmb_box)
		gmb_write_file('mid/receiver.v', gmb_receiver)
		gmb_write_file('main.v', gmb_main)
		compile := os.exec([@VEXE, os.join_path(gmb_root, 'main.v'), '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	run := os.exec([bin, name])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// A generic function in an imported module (`mid`) is specialized with a type argument that is
// itself a main-module generic instance whose BASE collides by short name with a same-named generic
// in the callee module — `main.Box[string]` while `mid.Box[T]` also exists. Inside the clone, a
// composite that nests that argument — here the struct literal `other.Cont[T]{}` with T =
// `Box[string]` — is resolved in `mid`, so the bare `Box` base must be locked to `main.Box`.
// Without the lock it binds to `mid.Box[string]` (whose fields differ, `x` not `v`), so storing the
// caller's `main.Box` value into it fails to compile. (Type inference already qualifies a bare
// top-level argument; the collision only surfaces once the bare base flows through a nested
// composite in the clone.)
fn test_generic_arg_locks_colliding_main_generic_base() {
	out := gmb_run_project('box')
	assert out == 'hi'
}

// A caller-owned non-generic struct can also collide with a concrete type in the module that
// declares a generic receiver. Keep the caller's type locked through both the generic function
// return and generic receiver method body. Otherwise `T{}` is rebound to `mid.Connection` while
// still carrying `main.Connection`'s default-field initializer, and receiver signatures can split
// between `QueryBuilder_Connection` and `QueryBuilder_mid__Connection` in generated C.
fn test_generic_receiver_keeps_colliding_main_struct_type() {
	out := gmb_run_project('receiver')
	assert out == 'connection'
}

const gmb_other = 'module other

pub struct Cont[T] {
pub mut:
	inner T
}
'

const gmb_box = 'module mid

import other

pub struct Box[T] {
pub mut:
	x T
}

pub fn boxify[T](v T) T {
	c := other.Cont[T]{
		inner: v
	}
	return c.inner
}
'

const gmb_receiver = 'module mid

pub struct Connection {}

pub struct QueryBuilder[T] {}

pub fn new_query[T]() &QueryBuilder[T] {
	return &QueryBuilder[T]{}
}

pub fn (qb_ &QueryBuilder[T]) map() T {
	mut qb := unsafe { qb_ }
	_ = qb
	return T{}
}
'

const gmb_main = "module main

import mid

struct Box[T] {
pub:
	v T
}

fn check_box() {
	b := Box[string]{
		v: 'hi'
	}
	got := mid.boxify(b)
	println(got.v)
}

enum ResourceKind {
	connection
}

struct Connection {
	kind ResourceKind = .connection
}

fn check_receiver() {
	qb := mid.new_query[Connection]()
	got := qb.map()
	println(got.kind)
}

fn main() {
	match arguments()[1] {
		'box' { check_box() }
		'receiver' { check_receiver() }
		else { panic('unknown collision case') }
	}
}
"
