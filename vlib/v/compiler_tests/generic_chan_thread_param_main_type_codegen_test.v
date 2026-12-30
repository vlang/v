import os
import v.tempname

const gct_root = os.join_path(os.vtmp_dir(), 'v_generic_chan_thread_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(gct_root) or {}
}

// Build on first use so each case can also run independently.
fn gct_run_project(name string) !string {
	bin := os.join_path(gct_root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		os.mkdir_all(os.join_path(gct_root, 'mid'))!
		os.write_file(os.join_path(gct_root, 'v.mod'), "Module { name: 'generic_chan_thread' }\n")!
		os.write_file(os.join_path(gct_root, 'mid', 'mid.v'), gct_mid)!
		main_file := os.join_path(gct_root, 'main.v')
		os.write_file(main_file, gct_main)!
		compile := os.exec([@VEXE, main_file, '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	run := os.exec([bin, name])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// A generic function in an imported module takes a `chan T` parameter. When specialized from
// `main` with a program type (`Context`) that collides by short name with a same-named type in
// the callee module, the channel payload must be pinned to the program type (`main.Context`),
// not rebased to the callee module's `mid.Context`. Two things must hold: `chan T` must have its
// payload substituted at all (otherwise the unresolved `T` lowers to a bogus `int` channel), and
// the substituted `Context` must be collision-locked to `main.` (otherwise the channel and the
// `v T` argument get the callee module's ABI and the C compiler rejects the call). The received
// value carries `.name`, a field only the program `Context` has, so the run proves the program
// type survived end-to-end.
fn test_chan_generic_param_locks_nested_main_type() {
	out := gct_run_project('chan_context')!
	assert out == 'got: hello'
}

// The same `chan T` generic used with a non-colliding program type must also work: the payload
// is substituted so the channel element is the concrete type rather than a defaulted `int`.
fn test_chan_generic_param_non_colliding() {
	out := gct_run_project('chan_payload')!
	assert out == 'got: hello'
}

// A generic function taking a `thread T` handle must substitute the payload the same way, so the
// specialized signature carries a real thread handle (`__v_thread`) returning the concrete type
// rather than leaving the placeholder `thread T` (which resolves the unsubstituted `T` to a bogus
// `int` thread element). Exercised with a non-colliding program type.
fn test_thread_generic_param_substitutes_payload() {
	out := gct_run_project('thread_payload')!
	assert out == 'got: threaded'
}

// A generic function that CREATES a channel inside its body (`ch := chan T{cap: 1}`), rather than
// receiving one as a parameter, must lock a colliding program payload to `main.` on the channel
// literal itself. The literal's type is a composite `chan main.Context`, so the collision lock is
// nested, not a leading `main.`; without matching a nested `main.` the literal round-trips through
// the callee module and the channel is built with that module's homonym `Context` (wrong element
// size/ABI), so pushing the program `Context` value into it fails to compile.
fn test_chan_literal_inside_body_locks_nested_main_type() {
	out := gct_run_project('chan_literal')!
	assert out == 'got: inside'
}

const gct_mid = 'module mid

pub struct Context {
pub:
	id int
}

pub fn send_one[T](ch chan T, v T) {
	ch <- v
}

pub fn joiner[T](t thread T) T {
	return t.wait()
}

pub fn make_and_send[T](v T) chan T {
	ch := chan T{cap: 1}
	ch <- v
	return ch
}
'

const gct_main = "module main

import mid

struct Context {
pub:
	name string
}

struct Payload {
pub:
	name string
}

fn chan_context() {
	ch := chan Context{cap: 1}
	mid.send_one[Context](ch, Context{
		name: 'hello'
	})
	got := <-ch
	println('got: ' + got.name)
}

fn chan_payload() {
	ch := chan Payload{cap: 1}
	mid.send_one[Payload](ch, Payload{
		name: 'hello'
	})
	got := <-ch
	println('got: ' + got.name)
}

fn make_it() Payload {
	return Payload{
		name: 'threaded'
	}
}

fn thread_payload() {
	t := spawn make_it()
	c := mid.joiner[Payload](t)
	println('got: ' + c.name)
}

fn chan_literal() {
	ch := mid.make_and_send[Context](Context{
		name: 'inside'
	})
	got := <-ch
	println('got: ' + got.name)
}

fn main() {
	match arguments()[1] {
		'chan_context' { chan_context() }
		'chan_payload' { chan_payload() }
		'thread_payload' { thread_payload() }
		'chan_literal' { chan_literal() }
		else { panic('unknown generic channel or thread case') }
	}
}
"
