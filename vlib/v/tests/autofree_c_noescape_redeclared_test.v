// vtest build: !windows
import os

// With -autofree, a C function with `@[noescape]` only reads its argument, also if it is declared
// more than once with the same promise, or if a `@[manualfree]` function calls it.
const autofree_c_noescape_redeclared_source = "import os

#include <stdlib.h>

@[noescape: 's']
fn C.atol(s &char) i64

@[noescape: 'text']
fn C.atol(text &char) i64

@[noescape: 's']
fn C.atoi(s &char) i32

fn C.atoi(s &char) i32

@[noescape: 's']
fn C.atoll(s &char) i64

fn new_text(i int) string {
	return 'x\${i}'
}

fn agree(text string) bool {
	return C.atol(&char(text.str)) == 0
}

// One declaration makes no promise, so C.atoi can keep the text.
fn differ(text string) bool {
	return C.atoi(&char(text.str)) == 0
}

@[manualfree]
fn manual(text string) bool {
	return C.atoll(&char(text.str)) == 0
}

// The result of the function is the text itself.
@[manualfree]
fn manual_result(text string) string {
	if C.atoll(&char(text.str)) == 0 {
		return unsafe { text }
	}
	return ''
}

fn main() {
	eprintln('BEGIN agree')
	for i in 0 .. 3 {
		assert agree(new_text(i))
	}
	eprintln('END agree')
	eprintln('BEGIN differ')
	for i in 0 .. 3 {
		assert differ(new_text(i))
	}
	eprintln('END differ')
	eprintln('BEGIN manual')
	for i in 0 .. 3 {
		assert manual(new_text(i))
	}
	eprintln('END manual')
	eprintln('BEGIN getenv')
	for i in 0 .. 3 {
		assert (os.getenv_opt(new_text(i)) or { 'none' }) == 'none'
	}
	eprintln('END getenv')
	eprintln('BEGIN access')
	for i in 0 .. 3 {
		assert !os.is_readable('missing/' + new_text(i))
		assert !os.is_writable('missing/' + new_text(i))
	}
	eprintln('END access')
	mut kept := []string{}
	for i in 0 .. 3 {
		kept << manual_result(new_text(i))
	}
	more := [new_text(7), new_text(8), new_text(9)]
	assert more.len == 3
	assert kept == ['x0', 'x1', 'x2']
	println('ok')
}
"

fn test_autofree_frees_the_argument_of_a_c_function_that_is_declared_again() {
	root := os.join_path(os.vtmp_dir(), 'autofree_c_noescape_redeclared_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_c_noescape_redeclared_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['agree', 'differ', 'manual', 'getenv', 'access'] {
			lines := out.output.all_after('BEGIN ${name}').all_before('END ${name}').split_into_lines()
			allocations := lines.filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			frees := lines.filter(it.contains('free ptr:')).len
			assert allocations > 0, '${jobs} ${name}: ${out.output}'
			expected := if name == 'differ' { 0 } else { allocations }
			assert frees == expected, '${jobs} ${name}: ${frees} of ${allocations} freed'
		}
	}
}
