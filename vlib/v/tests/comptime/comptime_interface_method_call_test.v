import os

fn run_interface_comptime_case(source string, shadow_module string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'comptime_interface_method_call_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'shadow')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, source) or { panic(err) }
	if shadow_module.len > 0 {
		os.write_file(os.join_path(root, 'shadow', 'shadow.v'), shadow_module) or { panic(err) }
	}
	return os.exec([@VEXE, '-nocolor', '-path', root, 'run', path])
}

fn check_interface_comptime_case(source string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'comptime_interface_method_call_check_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	os.write_file(path, source) or { panic(err) }
	return os.exec([@VEXE, '-nocolor', '-no-builtin', '-check', path])
}

fn test_comptime_interface_method_call_dispatches_to_concrete_implementations() {
	result := run_interface_comptime_case('
module main
import shadow

interface Named {
	name() string
	tag(prefix string) string
}

struct Dog {
	label string
}

fn (d Dog) name() string { return "dog:\${d.label}" }
fn (d Dog) tag(prefix string) string { return "\${prefix}dog:\${d.label}" }

struct Cat {
	label string
}

fn (c Cat) name() string { return "cat:\${c.label}" }
fn (c Cat) tag(prefix string) string { return "\${prefix}cat:\${c.label}" }

@[comptime]
fn describe(x Named) string {
	return x.name() + "|" + x.tag("p:")
}

const dog = describe(Dog{ label: "rex" })
const cat = describe(Cat{ label: "mimi" })
const explicit_cast = describe(Named(Dog{ label: "rex2" }))

fn main() {
	assert dog == "dog:rex|p:dog:rex"
	assert cat == "cat:mimi|p:cat:mimi"
	assert explicit_cast == "dog:rex2|p:dog:rex2"
	println("ok")
}
', 'module shadow

pub struct Named {}

pub fn (n Named) name() string { return "wrong:shadow.Named.name" }
pub fn (n Named) tag(prefix string) string { return "wrong:shadow.Named.tag" }
')
	assert result.exit_code == 0, result.output
	assert result.output.contains('ok'), result.output
}

fn test_comptime_fn_interface_method_call_through_params_fields_and_forwarding() {
	result := run_interface_comptime_case('
module main

interface Named {
	name() string
}

struct Dog {
	label string
}

fn (d Dog) name() string { return "dog:\${d.label}" }

struct Cat {
	label string
}

fn (c Cat) name() string { return "cat:\${c.label}" }

struct Holder {
	pet Named
}

comptime fn describe(x Named) string {
	return forward(x)
}

comptime fn forward(x Named) string {
	return x.name()
}

comptime fn from_field(h Holder) string {
	return h.pet.name()
}

const dog = describe(Dog{ label: "a" })
const cat = describe(Cat{ label: "b" })
const field_dog = from_field(Holder{ pet: Dog{ label: "c" } })

fn main() {
	assert dog == "dog:a"
	assert cat == "cat:b"
	assert field_dog == "dog:c"
	println("ok")
}
', '')
	assert result.exit_code == 0, result.output
	assert result.output.contains('ok'), result.output
}

fn test_comptime_interface_method_call_dispatches_scalar_str_method() {
	result := run_interface_comptime_case('
module main

interface Describable {
	str() string
}

@[comptime]
fn show(x Describable) string {
	return x.str()
}

const shown = show(42)

fn main() {
	assert shown == "42"
	println("ok")
}
', '')
	assert result.exit_code == 0, result.output
	assert result.output.contains('ok'), result.output
}

fn test_comptime_interface_method_call_dispatches_mutable_interface_receiver() {
	result := run_interface_comptime_case('
module main

interface Counter {
	bump() int
}

struct Cell {
mut:
	n int
}

fn (mut c Cell) bump() int {
	c.n += 1
	return c.n
}

@[comptime]
fn run(mut x Counter) int {
	return x.bump() + x.bump()
}

const result = run(mut Cell{})

fn main() {
	assert result == 3
	println("ok")
}
', '')
	assert result.exit_code == 0, result.output
	assert result.output.contains('ok'), result.output
}

fn test_comptime_interface_method_call_rejects_undeclared_method() {
	result := check_interface_comptime_case('
module main

interface Named {
	name() string
}

struct Dog {}

fn (d Dog) name() string { return "dog" }

@[comptime]
fn describe(x Named) string {
	return x.missing()
}

const result = describe(Dog{})

fn main() {}
')
	assert result.exit_code != 0, result.output
	assert result.output.contains('missing'), result.output
	assert result.output.contains('compile-time evaluation failed'), result.output
}
