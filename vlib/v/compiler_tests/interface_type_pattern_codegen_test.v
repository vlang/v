import os
import v.tempname

const interface_pattern_root = os.join_path(os.vtmp_dir(), 'v_interface_type_pattern_${tempname.unique_token()}')

fn testsuite_begin() {
	os.mkdir(interface_pattern_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(interface_pattern_root) or {}
}

fn write_interface_pattern_module(name string, source string) ! {
	dir := os.join_path(interface_pattern_root, name)
	os.mkdir(dir)!
	os.write_file(os.join_path(dir, name + '.v'), source)!
}

// Build on first use so either test can run independently.
fn interface_pattern_bin() !string {
	bin := os.join_path(interface_pattern_root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		write_interface_pattern_module('ifacepkg', interface_pattern_ifacepkg)!
		write_interface_pattern_module('shapes', interface_pattern_shapes)!
		src := os.join_path(interface_pattern_root, 'main.v')
		os.write_file(src, interface_pattern_main)!
		compile := os.exec([@VEXE, src, '-b', 'c', '-o', bin])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	return bin
}

fn test_interface_type_patterns_resolve_imported_concrete_types() {
	bin := interface_pattern_bin()!
	c_code := os.read_file('${bin}.c')!
	is_foo_c := c_code.find_between('bool ifacepkg__is_foo(ifacepkg__Thing x) {', '\n}\n')
	assert is_foo_c.contains('x._typ =='), c_code
	assert !c_code.contains('return x._object != NULL;'), c_code
	assert !c_code.contains('x == Foo'), c_code
	assert !c_code.contains('x == Bar'), c_code
	assert !c_code.contains('n.age'), c_code
	assert !c_code.contains('x.Box'), c_code

	run := os.exec([bin, 'imported'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true\nfalse\ntrue\nfalse\ntrue\nfalse\nfoo\nbar\nAda:37\nb:4'
}

fn test_interface_type_patterns_resolve_aliases_and_embedded_interfaces() {
	bin := interface_pattern_bin()!
	c_code := os.read_file('${bin}.c')!
	is_rect_c := c_code.find_between('bool is_rect(shapes__Shape s) {', '\n}\n')
	assert is_rect_c.contains('s._typ =='), c_code
	assert !is_rect_c.contains('return true;'), is_rect_c
	classify_c := c_code.find_between('string classify(shapes__Shape s) {', '\n}\n')
	assert classify_c.contains('s._typ =='), c_code
	assert !classify_c.contains('s == shapes__Rect'), classify_c
	assert !classify_c.contains('s == sh__Rect'), classify_c
	classify_embedded_c := c_code.find_between('string classify_embedded(Base base) {', '\n}\n')
	assert classify_embedded_c.contains('base._typ =='), c_code
	assert !classify_embedded_c.contains('base == Child'), classify_embedded_c
	assert !classify_embedded_c.contains('base == main__Child'), classify_embedded_c

	run := os.exec([bin, 'aliases'])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true\nfalse\nrect\nother\nchild:8\nbase:3', run.output
}

const interface_pattern_ifacepkg = "module ifacepkg

pub interface Thing {
	name() string
}

pub struct Foo {}

pub fn (f Foo) name() string {
	return 'foo'
}

pub struct Bar {}

pub fn (b Bar) name() string {
	return 'bar'
}

pub fn make_foo() Thing {
	return Foo{}
}

pub fn make_bar() Thing {
	return Bar{}
}

pub fn is_foo(x Thing) bool {
	return x is Foo
}

pub fn classify(x Thing) string {
	match x {
		Foo {
			return 'foo'
		}
		Bar {
			return 'bar'
		}
		else {
			return 'else'
		}
	}
}
"

const interface_pattern_shapes = 'module shapes

pub interface Shape {
	area() int
}

pub struct Rect {
pub:
	w int
}

pub fn (r Rect) area() int {
	return r.w
}

pub struct Circle {
pub:
	r int
}

pub fn (c Circle) area() int {
	return c.r
}

pub fn make_rect() Shape {
	return Rect{
		w: 3
	}
}

pub fn make_circle() Shape {
	return Circle{
		r: 4
	}
}
'

const interface_pattern_main = 'import ifacepkg { Foo }
import shapes as sh
import shapes { Shape }

interface Named {
	name string
}

struct User {
	name string
	age  int
}

fn describe_named(n Named) string {
	return match n {
		User { n.name + ":" + int_str(n.age) }
		else { n.name }
	}
}

interface Labelled {
	label string
}

struct Box {
	label string
	size  int
}

struct Other {
	label string
}

type BoxSum = Box | Other

fn describe_labelled(x Labelled) string {
	return match x {
		Box { x.label + ":" + int_str(x.size) }
		else { x.label }
	}
}

fn check_imported() {
	foo := ifacepkg.make_foo()
	bar := ifacepkg.make_bar()
	println(ifacepkg.is_foo(foo).str())
	println(ifacepkg.is_foo(bar).str())
	println((foo is ifacepkg.Foo).str())
	println((bar is ifacepkg.Foo).str())
	println((foo is Foo).str())
	println((bar is Foo).str())
	println(ifacepkg.classify(foo))
	println(ifacepkg.classify(bar))
	println(describe_named(User{
		name: "Ada"
		age: 37
	}))
	println(describe_labelled(Box{
		label: "b"
		size: 4
	}))
}

fn is_rect(s Shape) bool {
	return s is sh.Rect
}

fn classify(s Shape) string {
	return match s {
		sh.Rect { "rect" }
		else { "other" }
	}
}

fn check_aliases() {
	rect := sh.make_rect()
	circle := sh.make_circle()
	println(is_rect(rect).str())
	println(is_rect(circle).str())
	println(classify(rect))
	println(classify(circle))
	println(classify_embedded(Item{
		n: 7
	}))
	println(classify_embedded(Plain{
		n: 3
	}))
}

interface Base {
	get() int
}

interface Child {
	Base
	extra() int
}

struct Plain {
	n int
}

fn (p Plain) get() int {
	return p.n
}

struct Item {
	n int
}

fn (i Item) get() int {
	return i.n
}

fn (i Item) extra() int {
	return i.n + 1
}

fn classify_embedded(base Base) string {
	return match base {
		Child { "child:" + int_str(base.extra()) }
		else { "base:" + int_str(base.get()) }
	}
}

fn main() {
	match arguments()[1] {
		"imported" { check_imported() }
		"aliases" { check_aliases() }
		else { panic("unknown interface pattern case") }
	}
}
'
