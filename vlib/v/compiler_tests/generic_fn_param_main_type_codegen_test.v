import os
import v.tempname

const gfp_root = os.join_path(os.vtmp_dir(), 'v_generic_fn_param_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(gfp_root) or {}
}

// Build on first use so each test can run independently.
fn gfp_run_project(name string) !string {
	bin := os.join_path(gfp_root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		for path, source in gfp_files {
			file := os.join_path(gfp_root, path)
			os.mkdir_all(os.dir(file))!
			os.write_file(file, source)!
		}
		compile := os.exec([@VEXE, os.join_path(gfp_root, 'main.v'), '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	run := os.exec([bin, name])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// A generic function in an imported module carries a function-typed parameter whose signature
// mentions the type parameter (`cb fn (T)`). When it is specialized from `main` with a program
// type (`Context`) that collides by short name with a same-named type in the callee module,
// the nested `T` inside `fn (T)` must be pinned to the program type (`main.Context`) rather than
// rebased to the callee module's `mid.Context`. Otherwise the generated callback typedef has the
// wrong ABI and the C compiler rejects the call. This guards the fn-signature branch of the
// collision lock (`lock_colliding_main_generic_type_text` recursing through fn param/return
// types, and `specialized_signature_type_text` returning the locked spelling directly).
fn test_fn_typed_generic_param_locks_nested_main_type() {
	out := gfp_run_project('callback_param')!
	assert out == 'got: hello'
}

// The nested program type must also be locked when it appears in the return position of a
// function-typed parameter (`cb fn (T) T`), not only in a parameter position.
fn test_fn_typed_generic_param_locks_nested_main_type_in_return() {
	out := gfp_run_project('callback_return')!
	assert out == 'ret: hi!'
}

fn test_sizeof_generic_argument_keeps_its_module() {
	out := gfp_run_project('layout_size')!
	assert out == '16\n16'
}

// Keep a matching type name in both modules for each callback signature.
// The return case uses a mutable name field.
const gfp_files = {
	'v.mod':       "Module { name: 'generic_fn_param' }\n"
	'mid/mid.v':   'module mid

pub struct Context {
pub:
	id int
}

pub fn wrap[T](cb fn (T), v T) {
	cb(v)
}

pub struct ReturnContext {
pub:
	id int
}

pub fn transform[T](cb fn (T) T, v T) T {
	return cb(v)
}
'
	'peer/peer.v': 'module peer

pub struct Layout {
	x i64
}

pub fn size_of[T](_ T) int {
	return int(sizeof(T))
}
'
	'main.v':      "module main

import mid
import peer

struct Context {
pub:
	name string
}

fn callback_param() {
	c := Context{
		name: 'hello'
	}
	mid.wrap[Context](fn (x Context) {
		println('got: ' + x.name)
	}, c)
}

struct ReturnContext {
pub mut:
	name string
}

fn callback_return() {
	c := ReturnContext{
		name: 'hi'
	}
	r := mid.transform[ReturnContext](fn (x ReturnContext) ReturnContext {
		return ReturnContext{
			name: x.name + '!'
		}
	}, c)
	println('ret: ' + r.name)
}

struct Layout {
	x i64
	y i64
}

fn layout_size() {
	println(peer.size_of(Layout{}))
	println(int(sizeof(Layout)))
}

fn main() {
	match arguments()[1] {
		'callback_param' { callback_param() }
		'callback_return' { callback_return() }
		'layout_size' { layout_size() }
		else { panic('unknown generic type case') }
	}
}
"
}
