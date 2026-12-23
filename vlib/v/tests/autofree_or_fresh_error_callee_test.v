import os

// With -autofree, an `or` block that only reads `err` frees it when every error that the
// called function returns is new: an interpolated message, an error struct, an error that
// helper functions build, or one that a method returns or propagates.
const autofree_or_fresh_error_callee_source = "module main

import os

struct Name {
	schema string
	column string
}

struct NoColumn {
	Error
	name Name
}

fn (e NoColumn) msg() string {
	return 'no column \${e.name.column}'
}

fn name_of(schema string, column string) Name {
	return Name{
		schema: schema
		column: column
	}
}

fn no_column(schema string, column string) IError {
	return NoColumn{
		name: name_of(schema, column)
	}
}

fn interp(i int) !int {
	if i % 2 == 1 {
		return error('odd \${i}')
	}
	return i
}

fn custom(i int) !int {
	if i % 2 == 1 {
		return NoColumn{
			name: Name{'s'.repeat(i), 'c'.repeat(i)}
		}
	}
	return i
}

struct Table {
	schema  string
	columns []string
}

fn (t Table) column(name string) !int {
	for i, column in t.columns {
		if column == name {
			return i
		}
	}
	return no_column(t.schema, name)
}

fn propagate(t Table, name string) !int {
	return t.column(name)! + 1
}

struct Holder {
	err IError
}

const shared_error = error('shared')

fn with_message(message string) !int {
	return error(message)
}

fn with_holder(h Holder) !int {
	return h.err
}

fn with_param(e IError) !int {
	return e
}

fn coded(i int) !int {
	if i > 0 {
		return error_with_code('coded \${i}', i)
	}
	return i
}

fn wrapped(message string) IError {
	return error_with_code(message, 7)
}

fn forward(i int) !int {
	return if i % 2 == 0 { (interp(i)) } else { coded(i) }
}

fn forward_param(e IError) !int {
	return with_param(e)
}

fn forward_paren(e IError) !int {
	return (with_param(e))
}

fn forward_if(e IError, i int) !int {
	return if i > 0 { with_param(e) } else { coded(1) }
}

fn forward_match(e IError, i int) !int {
	return match i {
		0 { coded(1) }
		else { with_param(e) }
	}
}

struct MyErr {
	Error
	name string
}

fn (e MyErr) msg() string {
	return e.name
}

fn fail[T](e T) !int {
	return e
}

struct Box[T] {
	e T
}

fn (b Box[T]) fail() !int {
	return b.e
}

fn with_pointer(e &MyErr) !int {
	return e
}

type TextErr = string

fn (e TextErr) msg() string {
	return e
}

fn (e TextErr) code() int {
	return 1
}

fn with_alias(s string) !int {
	return TextErr(s)
}

fn same(s string) string {
	return s
}

fn with_same(s string) !int {
	return error(same(s))
}

// A literal that omits a field shares the storage of a const that is the default.
const default_name = 'name'.repeat(os.args.len)
const default_list = ['item'.repeat(os.args.len)]

struct DefaultName {
	Error
	name string = default_name
}

struct DefaultList {
	Error
	list []string = default_list
}

struct DefaultElement {
	Error
	list []string = [default_name]
}

struct DefaultIf {
	Error
	name string = if os.args.len > 0 { default_name } else { 'none' }
}

struct DefaultNested {
	Error
	inner Name = Name{
		column: default_name
	}
}

struct DefaultOuter {
	Error
	inner DefaultName
}

fn (e DefaultName) msg() string {
	return e.name
}

fn default_error(i int) !int {
	match i {
		0 { return DefaultName{} }
		1 { return DefaultList{} }
		2 { return DefaultElement{} }
		3 { return DefaultIf{} }
		4 { return DefaultNested{} }
		else { return DefaultOuter{} }
	}
}

fn default_name_error() !int {
	return DefaultName{}
}

fn default_list_error() !int {
	return DefaultList{}
}

fn default_element_error() !int {
	return DefaultElement{}
}

fn default_if_error() !int {
	return DefaultIf{}
}

fn default_nested_error() !int {
	return DefaultNested{}
}

fn default_outer_error() !int {
	return DefaultOuter{}
}

fn make_default_name() DefaultName {
	return DefaultName{}
}

// A default that is new storage does not keep the error from being freed.
struct DefaultFresh {
	Error
	name string = 'fresh'.repeat(os.args.len + 1)
}

fn default_fresh() !int {
	return DefaultFresh{}
}

fn check_defaults() {
	mut n := 0
	for i in 0 .. 3 {
		n += default_name_error() or { 1 }
		n += default_list_error() or { 1 }
		n += default_element_error() or { 1 }
		n += default_if_error() or { 1 }
		n += default_nested_error() or { 1 }
		n += default_outer_error() or { 1 }
		n += default_error(i) or { 1 }
		n += default_error(i + 3) or { 1 }
		n += make_default_name().msg().len
	}
	assert n == 24 + 3 * default_name.len
	assert default_name == 'name'.repeat(os.args.len)
	assert default_list == ['item'.repeat(os.args.len)]
	eprintln('BEGIN default_fresh')
	for _ in 0 .. 3 {
		n += default_fresh() or { 1 }
	}
	eprintln('END default_fresh')
}

fn main() {
	check_defaults()
	t := Table{'s'.repeat(2), ['a'.repeat(1), 'b'.repeat(1)]}
	mut n := 0
	eprintln('BEGIN interp')
	for i in 0 .. 4 {
		n += interp(i) or { 0 }
	}
	eprintln('END interp')
	eprintln('BEGIN custom')
	for i in 0 .. 4 {
		n += custom(i) or { 0 }
	}
	eprintln('END custom')
	eprintln('BEGIN method')
	for name in ['a', 'x', 'b', 'y'] {
		n += t.column(name) or { 10 }
	}
	eprintln('END method')
	eprintln('BEGIN propagate')
	for name in ['a', 'x'] {
		n += propagate(t, name) or { 0 }
	}
	eprintln('END propagate')
	eprintln('BEGIN coded')
	for i in 0 .. 3 {
		n += coded(i) or { 1 }
	}
	eprintln('END coded')
	eprintln('BEGIN forward')
	for i in 0 .. 4 {
		n += forward(i) or { 0 }
	}
	eprintln('END forward')
	coded(os.args.len) or { println(err) }
	println(wrapped('wrapped \${n}'))
	// These errors belong to someone else, so they must not be freed.
	// Their strings depend on a run time value, so that they are not made literals.
	one := os.args.len
	message := 'm'.repeat(3 * one)
	h := Holder{error('held'.repeat(2 * one))}
	e := error('param'.repeat(2 * one))
	my_err := MyErr{
		name: 'mine'.repeat(2 * one)
	}
	for _ in 0 .. 2 {
		n += with_message(message) or { 1 }
		n += with_holder(h) or { 1 }
		n += with_param(e) or { 1 }
		n += (fn () !int {
			return shared_error
		})() or { 1 }
	}
	for i in 0 .. 3 {
		n += forward_param(e) or { 1 }
		n += forward_paren(e) or { 1 }
		n += forward_if(e, i) or { 1 }
		n += forward_match(e, i) or { 1 }
		n += fail[MyErr](my_err) or { 1 }
		n += Box[MyErr]{my_err}.fail() or { 1 }
		n += with_pointer(&my_err) or { 1 }
		n += with_alias(message) or { 1 }
		n += with_same(message) or { 1 }
	}
	assert message == 'mmm'
	assert h.err.msg() == 'heldheld'
	assert e.msg() == 'paramparam'
	assert shared_error.msg() == 'shared'
	assert my_err.name == 'minemine'
	assert n == 2 + 2 + 21 + 1 + 2 + 2 + 8 + 27
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_or_fresh_error_callee() {
	root := os.join_path(os.vtmp_dir(), 'autofree_or_fresh_error_callee_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_or_fresh_error_callee_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		assert out.output.contains('coded 1; code: 1'), out.output
		assert out.output.contains('wrapped 30; code: 7'), out.output
		for name in ['interp', 'custom', 'method', 'propagate', 'coded', 'forward', 'default_fresh'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
