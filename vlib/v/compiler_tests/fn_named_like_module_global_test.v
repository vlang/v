import os

// A module's own function is what its bare name means in that module, also when another
// module declares a global of that name. Other modules still reach the global, and a module
// that declares both keeps seeing its global.
fn write_fixture(name string, global_decls string, main_source string) !string {
	root := os.join_path(os.vtmp_dir(), 'fn_named_like_module_global_${name}_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'ctl'))!
	os.mkdir_all(os.join_path(root, 'user'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fixture' }\n")!
	os.write_file(os.join_path(root, 'ctl', 'ctl.v'), 'module ctl

${global_decls}

pub struct Box {
pub:
	handler fn (int) int = unsafe { nil }
}

pub fn call(handler fn (int) int) int {
	return if handler == unsafe { nil } { -1 } else { handler(20) }
}

pub fn call_boxed(box Box) int {
	return call(box.handler)
}
')!
	os.write_file(os.join_path(root, 'main.v'), main_source)!
	return root
}

fn run_fixture(root string) ![]string {
	result := os.exec([@VEXE, '-enable-globals', 'run', root])
	assert result.exit_code == 0, result.output
	return result.output.split_into_lines()
}

const uses_of_hook = '
fn hook(n int) int {
	return n + 1
}

fn give() fn (int) int {
	return hook
}

fn apply[T](value T) int {
	return ctl.call(hook) + int(value)
}

fn main() {
	println(ctl.call(hook))
	println(ctl.call_boxed(ctl.Box{ handler: hook }))
	println(ctl.call(give()))
	println(hook(20))
	println(apply(u8(0)))
	handlers := [hook]
	println(ctl.call(handlers[0]))
	mut handler := hook
	handler = hook
	println(ctl.call(handler))
	closure := fn () int {
		return ctl.call(hook)
	}
	println(closure())
	thread_result := spawn hook(20)
	println(thread_result.wait())
}
'

fn test_main_fn_is_not_another_modules_global() {
	for name, global_decls in {
		'private':    '__global hook fn (int) int'
		'public':     'pub __global hook fn (int) int'
		'other_type': '__global hook int'
	} {
		for module_decl in ['module main\n', ''] {
			root := write_fixture(name, global_decls, '${module_decl}\nimport ctl\n${uses_of_hook}')!
			defer(fn) { os.rmdir_all(root) or {} }
			assert run_fixture(root)! == []string{len: 9, init: '21'}, '${name} `${module_decl}`'
		}
	}
}

fn test_main_selector_is_not_another_modules_global() {
	root := write_fixture('selector', '__global hook fn (int) int', 'module main

import ctl

fn hook(n int) int {
	return n + 1
}

fn main() {
	println(ctl.call(main.hook))
}
')!
	defer { os.rmdir_all(root) or {} }
	assert run_fixture(root)! == ['21']
}

fn test_module_fn_is_not_another_modules_global() {
	root := write_fixture('module', 'pub __global (
	hook   fn (int) int
	number int
)

pub fn set() {
	hook = fn (n int) int {
		return n + 100
	}
	number = 7
}', 'import ctl
import user

fn hook(n int) int {
	return n + 1
}

fn main() {
	ctl.set()
	println(ctl.call(hook))
	println(ctl.call(ctl.hook))
	println(ctl.number)
	println(user.global())
	println(user.call_global())
	println(user.own_fn())
}
')!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'user', 'user.v'), 'module user

import ctl

fn number(n int) int {
	return n + 3
}

pub fn global() int {
	return ctl.call(hook)
}

pub fn call_global() int {
	return hook(1)
}

pub fn own_fn() int {
	return ctl.call(number)
}
')!
	assert run_fixture(root)! == ['21', '120', '7', '120', '101', '23']
}

fn test_global_of_the_same_module_comes_before_its_fn() {
	root := write_fixture('own_global', '__global hook fn (int) int', 'import ctl

__global hook = fn (n int) int {
	return n + 5
}

fn hook(n int) int {
	return n + 1
}

fn main() {
	println(ctl.call(hook))
}
')!
	defer { os.rmdir_all(root) or {} }
	assert run_fixture(root)! == ['25']
}
