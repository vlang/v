module main

import os
import v.cmdexec

fn test_static_method_c_names_are_readable_and_keep_source_names_distinct() ! {
	root := os.join_path(os.vtmp_dir(), 'static_method_names_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'any'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'static_method_names' }\n")!
	os.write_file(os.join_path(root, 'any', 'loader.v'), 'module any

pub struct Loader {}

pub fn Loader.array_on_bool(value bool) int {
	return if value { 31 } else { 32 }
}
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

import any

interface IBox {
	static__tag() int
}

struct Box {}

fn (_ Box) static__tag() int { return 7 }

fn get_tag(box IBox) int { return box.static__tag() }

enum Token {
	static__tag
}

fn Token.tag() int { return 9 }

struct AppContainer {}

fn AppContainer.on_init(value int) int {
	return value + 1
}

fn (_ AppContainer) on_init(value int) int {
	return value + 2
}

fn int.tag(value int) int {
	return value + 1
}

fn int__static__tag(value string) string {
	return value + "!"
}

fn int_v_static_v_tag() int {
	return 5
}

fn bool__static__tag(value string) string {
	return value + "?"
}

fn bool.tag(value bool) bool {
	return !value
}

fn int.mutate(value int) int {
	return value + 1
}

fn int__static__mutate(mut values []string) string {
	values[0] += "!"
	return values[0]
}

struct Cache__static__State {
	value int
}

fn Cache__static__State.reset__static__now() int {
	return 6
}

fn main() {
	assert get_tag(Box{}) == 7
	assert Token.tag() == 9
	assert int(Token.static__tag) == 0
	assert Token.static__tag.str() == "static__tag"
	assert AppContainer.on_init(10) == 11
	assert AppContainer{}.on_init(10) == 12
	init := AppContainer.on_init
	assert init(20) == 21
	assert any.Loader.array_on_bool(true) == 31
	loader := any.Loader.array_on_bool
	assert loader(false) == 32
	tag := int.tag
	assert tag(3) == 4
	assert int__static__tag("readable") == "readable!"
	ordinary_tag := int__static__tag
	assert ordinary_tag("source") == "source!"
	assert int_v_static_v_tag() == 5
	bool_tag := bool.tag
	assert !bool_tag(true)
	ordinary_bool_tag := bool__static__tag
	assert ordinary_bool_tag("source") == "source?"
	mutate := int.mutate
	assert mutate(5) == 6
	mut values := ["mutable"]
	assert int__static__mutate(mut values) == "mutable!"
	assert values[0] == "mutable!"
	assert Cache__static__State.reset__static__now() == 6
	assert Cache__static__State{value: 7}.value == 7
}
')!
	output := os.join_path(root, 'program.c')
	generated := cmdexec.run(@VEXE, ['-nocache', '-b', 'c', '-gc', 'none', '-o', output, source])
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(output)!
	for symbol in ['AppContainer__static__on_init', 'any__Loader__static__array_on_bool',
		'int__static__tag', 'bool__static__tag'] {
		assert c_source.contains(' ${symbol}('), symbol
		assert c_source.count('${symbol}(') >= 2, symbol
	}
	// Declarations, calls and static function values must agree with each other,
	// including source identifiers that spell the generated static separator.
	result := cmdexec.run(@VEXE, ['-nocache', '-b', 'c', '-gc', 'none', 'run', source])
	assert result.exit_code == 0, result.output
	// Serial collection registers each signature before the next declaration
	// reads its own: a source name must not take the static method's alias.
	serial := cmdexec.run(@VEXE, ['-nocache', '-no-parallel', '-b', 'c', '-gc', 'none', 'run',
		source])
	assert serial.exit_code == 0, serial.output
}
