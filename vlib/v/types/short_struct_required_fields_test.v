module types

import v.parser
import v.pref

fn short_struct_required_errors(source string) []TypeError {
	path := 'short_struct_required.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.diagnostic_files[path] = true
	tc.check_semantics()
	return tc.errors.clone()
}

const short_struct_required_declarations = '
struct Task {
	name string
	run fn () @[required]
}
@[params]
struct Config {
	name string
	value int @[required]
}
struct Context {}
struct Nested {
	name string
	task Task
}
fn task(value Task) {}
fn config(value Config) {}
fn skipped(first ?int, second ?string, value Config) {}
fn nested(value Nested) {}
fn prefixed(prefix string, value Task) {}
fn (context Context) task(value Task) {}
'

fn test_short_struct_arguments_check_required_fields() {
	for call, field in {
		'task(name: "missing")':               'Task.run'
		'Context{}.task(name: "missing")':     'Task.run'
		'prefixed("prefix", name: "missing")': 'Task.run'
		'config(name: "missing")':             'Config.value'
		'skipped()':                           'Config.value'
		'skipped(name: "missing")':            'Config.value'
		'config()':                            'Config.value'
		'nested(name: "missing")':             'Task.run'
	} {
		errors := short_struct_required_errors(short_struct_required_declarations + '
fn main() {
	${call}
}
')
		assert errors.any(it.msg == 'field `${field}` must be initialized'), errors.str()
	}
}

fn test_short_struct_arguments_accept_initialized_required_fields() {
	errors := short_struct_required_errors(short_struct_required_declarations + '
fn main() {
	task(name: "ready", run: fn () {})
	Context{}.task(name: "ready", run: fn () {})
	prefixed("prefix", name: "ready", run: fn () {})
	config(name: "ready", value: 1)
	skipped(value: 1)
	skipped(2, value: 1)
	nested(name: "ready", task: Task{run: fn () {}})
}
')
	assert errors.len == 0, errors.str()
}
