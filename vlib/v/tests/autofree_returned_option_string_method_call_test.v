import os

// With -autofree, a `?string` method that returns another `?string` method call of a
// parameter (or of an element of one, as in a recursive call) returns a new string when
// the callee does. A method that returns a borrowed field through another one still
// keeps it alive.
const autofree_returned_option_string_method_call_source = "module main

struct E {
	op   string
	args []E
}

fn (e E) key_in(depth int) ?string {
	if e.op == 'fold' && e.args.len == 1 {
		return e.args[0].key_in(depth)
	}
	if e.op == '' {
		return none
	}
	mut args := []string{cap: e.args.len}
	for arg in e.args {
		args << arg.key_in(depth + 1)?
	}
	joined := args.join(', ')
	return '\${e.op}(\${joined})'
}

fn (e E) key() ?string {
	return e.key_in(0)
}

fn (e E) name_in() ?string {
	if e.op == '' {
		return none
	}
	return e.op
}

fn (e E) name() ?string {
	return e.name_in()
}

fn main() {
	e := E{'fold', [E{'f', [E{'a', []}, E{'b', []}]}]}
	mut total := 0
	eprintln('BEGIN recursive')
	for _ in 0 .. 3 {
		k := e.key_in(0) or { '' }
		total += k.len
	}
	eprintln('END recursive')
	eprintln('BEGIN method')
	for _ in 0 .. 3 {
		k := e.key() or { '' }
		total += k.len
	}
	eprintln('END method')
	op := 'gh'.repeat(2)
	b := E{op, []}
	eprintln('BEGIN borrowed')
	for _ in 0 .. 3 {
		n := b.name() or { '' }
		total += n.len
	}
	eprintln('END borrowed')
	assert b.op == 'ghgh'
	assert total == 78
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_option_string_method_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_option_string_method_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_option_string_method_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['recursive', 'method', 'borrowed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A cast, `unsafe`, a string alias and an array `init:` can give the string of a local another
// name, as can the caller of a function that returns it. A local with the result of a method that
// returns another method call must not free it then. The functions are made for `string` and for `?string` methods.
const autofree_passed_string_shared_head = "module main

type Str = string

struct Name {
	name string
}

struct E {
	op int
}

fn (e E) string_inner() string {
	return 'x\${e.op}'
}

fn (e E) string_key() string {
	return e.string_inner()
}

fn (e E) option_inner() ?string {
	if e.op < 0 {
		return none
	}
	return 'x\${e.op}'
}

fn (e E) option_key() ?string {
	return e.option_inner()
}

fn (s Str) same() Str {
	return s
}

fn same_alias(s Str) Str {
	return s
}

fn alias_to_string(s Str) string {
	return s
}

fn cast(s string) string {
	return string(s)
}

fn in_unsafe(s string) string {
	return unsafe { s }
}
"

const autofree_passed_string_shared_body = "
fn KIND_alias_method(e E) string {
	s := VALUE
	x := Str(s)
	y := x.same()
	println(y)
	return string(y)
}

fn KIND_alias_argument(e E) string {
	s := VALUE
	x := string(same_alias(s))
	y := alias_to_string(s)
	println(x + y)
	return y
}

fn KIND_cast_argument(e E) string {
	s := VALUE
	x := cast(s)
	println(x)
	return x
}

fn KIND_unsafe_argument(e E) string {
	s := VALUE
	x := in_unsafe(s)
	println(x)
	return x
}

fn KIND_unsafe_local(e E) string {
	s := VALUE
	x := unsafe { s }
	println(x)
	return x
}

fn KIND_reassigned_local(e E) string {
	mut s := ''
	for _ in 0 .. 2 {
		s = VALUE
	}
	x := cast(s)
	println(x)
	return x
}

fn KIND_returned(e E) string {
	s := VALUE
	return s
}

fn KIND_returned_local(e E) string {
	s := KIND_returned(e)
	x := cast(s)
	println(x)
	return x
}

fn KIND_array_init(e E) string {
	s := VALUE
	x := []string{len: 2, init: s}
	y := [2]string{init: s}
	z := []Name{len: 2, init: Name{
		name: s
	}}
	println(x)
	println(y)
	return x[1] + y[1] + z[0].name + z[1].name
}
"

const autofree_passed_string_shared_main = '
fn KIND_all(e E) {
	println(KIND_alias_method(e))
	println(KIND_alias_argument(e))
	println(KIND_cast_argument(e))
	println(KIND_unsafe_argument(e))
	println(KIND_unsafe_local(e))
	println(KIND_reassigned_local(e))
	println(KIND_returned_local(e))
	println(KIND_array_init(e))
}
'

fn test_autofree_passed_string_shared() {
	root := os.join_path(os.vtmp_dir(), 'autofree_passed_string_shared_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	values := {
		'string': 'e.string_key()'
		'option': "e.option_key() or { '' }"
	}
	mut text := autofree_passed_string_shared_head
	mut calls := ''
	mut expected := []string{}
	for kind, value in values {
		text += (autofree_passed_string_shared_body + autofree_passed_string_shared_main).replace('KIND',
			kind).replace('VALUE', value)
		calls += '\t${kind}_all(E{7})\n'
		s := 'x7'
		expected << [s, s, s + s, s, s, s, s, s, s, s, s, s, s, s]
		expected << ["['${s}', '${s}']", "['${s}', '${s}']", s.repeat(4)]
	}
	text += '\nfn main() {\n${calls}}\n'
	source := os.join_path(root, 'main.v')
	os.write_file(source, text) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.trim_space().split_into_lines() == expected, out.output
	run_passed_string_sanitized(root, source, expected)
}

// passed_string_sanitizer_works reports whether this machine can build and run a program with the
// address sanitizer of clang.
fn passed_string_sanitizer_works(root string) bool {
	clang := os.find_abs_path_of_executable('clang') or { return false }
	source := os.join_path(root, 'probe.c')
	exe := os.join_path(root, 'probe.exe')
	os.write_file(source, 'int main(void) { return 0; }\n') or { return false }
	return os.exec([clang, '-fsanitize=address', '-o', exe, source]).exit_code == 0
		&& os.exec([exe]).exit_code == 0
}

// run_passed_string_sanitized builds `source` with the address sanitizer, when it works here, and checks the
// output of the program.
fn run_passed_string_sanitized(root string, source string, expected []string) {
	if !passed_string_sanitizer_works(root) {
		eprintln('skipping the address sanitizer build')
		return
	}
	exe := os.join_path(root, 'main.exe')
	build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-cc', 'clang', '-cflags', '-fsanitize=address', '-o', exe, source])
	assert build.exit_code == 0, build.output
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == expected, run.output
}
