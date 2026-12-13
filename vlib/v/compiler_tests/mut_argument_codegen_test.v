import os
import v.tempname

// A call that returns scalars cannot return the address it was given, however many
// scalars, and whether or not they come in an Option: `n, err := read(mut &buf)` followed
// by `return n, err` leaves `buf` on the stack. One that returns a pointer among them
// still moves it, and so does one that returns a Result, whose error may keep the
// address; `mut &buf` is then the pointer the local is stored as. The Result
// producers retain it in an error branch so storage-borrow analysis cannot prove
// that their arguments never escape.
fn test_mut_address_arg_keeps_scalar_result_locals_on_the_stack() {
	root := os.join_path(os.vtmp_dir(), 'v3_mut_address_arg_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_path := os.join_path(root, 'main.v')
	source := 'module main

struct Entry {
mut:
	ino  u64
	name [16]u8
}

struct EntryError {
	Error
	entry &Entry
}

fn fill(mut e Entry) (u64, u64) {
	e.ino = 7
	return 0, 0
}

fn fill_result(mut e Entry) !u64 {
	if e.ino == 42 {
		return EntryError{entry: unsafe { e }}
	}
	e.ino = 11
	return 1
}

fn fill_option(mut e Entry) ?u64 {
	e.ino = 13
	return 2
}

fn fill_option_pair(mut e Entry) ?(u64, u64) {
	e.ino = 19
	return 5, 6
}

fn fill_result_pair(mut e Entry) !(u64, u64) {
	if e.ino == 42 {
		return EntryError{entry: unsafe { e }}
	}
	e.ino = 17
	return 3, 4
}

fn fill_and_keep(mut e Entry) (u64, &Entry) {
	e.ino = 9
	return 0, unsafe { e }
}

fn scalars() (u64, u64) {
	mut on_stack := Entry{}
	ret, err := fill(mut &on_stack)
	if err != 0 {
		return ret, err
	}
	return on_stack.ino, 0
}

fn forwarded() (u64, u64) {
	mut forwarded_on_stack := Entry{}
	return fill(mut &forwarded_on_stack)
}

fn result() !u64 {
	mut result_on_heap := Entry{}
	n := fill_result(mut &result_on_heap)!
	return n
}

fn forwarded_result() !u64 {
	mut forwarded_result_on_heap := Entry{}
	return fill_result(mut &forwarded_result_on_heap)
}

fn option() ?u64 {
	mut option_on_stack := Entry{}
	n := fill_option(mut &option_on_stack) or { return none }
	return n
}

fn forwarded_option() ?u64 {
	mut forwarded_option_on_stack := Entry{}
	return fill_option(mut &forwarded_option_on_stack)
}

fn option_pair() ?(u64, u64) {
	mut option_pair_on_stack := Entry{}
	a, b := fill_option_pair(mut &option_pair_on_stack)?
	return a, b
}

fn result_pair() !(u64, u64) {
	mut pair_on_heap := Entry{}
	a, b := fill_result_pair(mut &pair_on_heap)!
	return a, b
}

fn pointer() (u64, &Entry) {
	mut on_heap := Entry{}
	ret, kept := fill_and_keep(mut &on_heap)
	return ret, kept
}

fn main() {
	a, _ := scalars()
	b, _ := forwarded()
	c := result() or { 0 }
	d := forwarded_result() or { 0 }
	e := option() or { 0 }
	f, _ := result_pair() or { 0, 0 }
	g := forwarded_option() or { 0 }
	h, _ := option_pair() or { u64(0), u64(0) }
	_, kept := pointer()
	println(a + b + c + d + e + f + g + h + kept.ino)
}
'
	os.write_file(main_path, source) or { panic(err) }
	out_path := os.join_path(root, 'out.c')
	result := os.exec([@VEXE, '-gc', 'none', '-nocache', '-warn-about-allocs', '-o', out_path,
		main_path])
	assert result.exit_code == 0, result.output
	moved := 'allocation (local moved to the heap: '
	escapes := 'its fixed array storage may escape)'
	// `Entry` holds a fixed array, so returning its pointer directly or inside
	// an error is reported as escaping fixed-array storage.
	on_heap := {
		'result_on_heap':           escapes
		'forwarded_result_on_heap': escapes
		'pair_on_heap':             escapes
		'on_heap':                  escapes
	}
	assert result.output.count(moved) == on_heap.len, result.output
	for name, reason in on_heap {
		line := source.all_before('mut ${name} := ').count('\n') + 1
		assert result.output.contains('main.v:${line}:6: warning: ${moved}${reason}'), '${name}\n${result.output}'
	}
	c_code := os.read_file(out_path) or { panic(err) }
	assert c_code.contains('main__Entry on_stack = '), 'on_stack was moved to the heap'
	assert c_code.contains('fill(&on_stack)')
	assert c_code.contains('main__Entry forwarded_on_stack = '), 'forwarded_on_stack was moved to the heap'
	assert c_code.contains('fill(&forwarded_on_stack)')
	for name in ['option_on_stack', 'forwarded_option_on_stack', 'option_pair_on_stack'] {
		assert c_code.contains('main__Entry ${name} = '), '${name} was moved to the heap'
		assert c_code.contains('(&${name})'), '${name} is not passed by its address'
	}
	for name, _ in on_heap {
		assert c_code.contains('main__Entry* ${name} = '), '${name} was left on the stack'
		assert c_code.contains('(${name})'), '${name} is not passed as its storage'
		assert !c_code.contains('(&${name})'), '${name} is passed as the address of its storage'
	}
}

// A method promoted through the embedded fields of a generic `mut ctrl T`
// parameter is reached with an `&` on the embedded field. The parameter's C
// storage is a pointer (it is a `mut` parameter), but the V type of the ident is
// the value type, so the receiver used to be emitted as `ctrl.field` and the
// generated C did not compile. The shape needs the embedding chain to cross
// modules: the controller embeds an app struct that embeds a generic middleware
// struct declared in a third module.
fn test_generic_mut_param_promoted_method_through_embedded_fields() {
	dir := os.join_path(os.vtmp_dir(), 'v3_generic_mut_param_receiver_${tempname.unique_token()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.mkdir(os.join_path(dir, 'veblite'))!
	os.mkdir(os.join_path(dir, 'model'))!
	os.mkdir(os.join_path(dir, 'route'))!
	os.write_file(os.join_path(dir, 'v.mod'), 'Module{\n\tname: "mut_param_receiver"\n}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(dir, 'veblite', 'mw.v'), "module veblite

pub struct Mw[T] {
mut:
	used int
}

pub struct Opts[T] {
pub:
	handler fn (mut ctx T) bool
}

pub fn (mut m Mw[T]) use(o Opts[T]) {
	if o.handler != unsafe { nil } {
		m.used++
		println('use')
	}
}
") or { panic(err) }
	os.write_file(os.join_path(dir, 'model', 'app.v'), 'module model

import veblite

pub struct Ctx {}

pub struct App {
	veblite.Mw[Ctx]
}
') or { panic(err) }
	os.write_file(os.join_path(dir, 'route', 'route.v'), 'module route

import model
import veblite

pub struct App {
	model.App
}

pub struct Api {
	model.App
}

fn (mut app App) common_middleware[T](mut ctrl T, mut ctx model.Ctx) {
	ctrl.use(veblite.Opts[model.Ctx]{
		handler: fn (mut ctx model.Ctx) bool {
			return true
		}
	})
}

pub fn (mut app App) register_routes[T](mut ctrl T, path string, mut ctx model.Ctx) {
	app.common_middleware[T](mut ctrl, mut ctx)
	(ctrl).use(veblite.Opts[model.Ctx]{
		handler: fn (mut ctx model.Ctx) bool {
			return true
		}
	})
}
') or { panic(err) }
	os.write_file(os.join_path(dir, 'main.v'), "module main

import model
import route

fn main() {
	mut app := &route.App{}
	mut ctx := model.Ctx{}
	app.register_routes[route.Api](mut &route.Api{}, '/api', mut ctx)
	println('ok')
}
") or { panic(err) }
	out := os.join_path(dir, 'mut_param_receiver')
	compile := os.exec([@VEXE, '-nocache', '-o', out, dir])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'use\nuse\nok', run.output
}
