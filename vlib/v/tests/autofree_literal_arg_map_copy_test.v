import os

// A struct literal argument is freed after the call when the callee stores only a
// copy made with `.map()` of it, as a local argument is. `T{it.s.clone()}` in the
// `.map()` is a new value, so the `.map()` does not clone it again. A literal that
// projects a value another owner keeps, such as `T{xs[0].s}`, is still cloned.
const autofree_literal_arg_map_copy_source = "module main

struct T {
	s string
}

struct F {
	types []T
}

struct C {
mut:
	fs []F
	ts [][]T
}

// `T{f.types[0].s}` projects a string that `f` still owns, so the `.map()` result
// must clone it: the literal argument is freed after the call.
fn (mut c C) project(f F) {
	c.ts << f.types.map(T{f.types[0].s})
}

fn projected_local(n int) int {
	xs := [T{'k'.repeat(n)}]
	ys := xs.map(T{xs[0].s})
	return ys.len
}

fn projected_literal(n int) int {
	mut c := C{}
	c.project(F{[T{'j'.repeat(n)}]})
	return c.ts[0][0].s.len
}

fn (mut c C) reg(f F) {
	c.fs << F{
		types: f.types.map(T{it.s.clone()})
	}
}

fn literal(n int) int {
	mut c := C{}
	c.reg(F{[T{'x'.repeat(n)}]})
	return c.fs.len
}

fn local(n int) int {
	mut c := C{}
	f := F{[T{'x'.repeat(n)}]}
	c.reg(f)
	return c.fs.len
}

fn main() {
	eprintln('BEGIN map')
	for _ in 0 .. 3 {
		mut c := C{}
		f := F{[T{'y'.repeat(3)}]}
		c.reg(f)
		assert c.fs[0].types[0].s == 'yyy'
	}
	eprintln('END map')
	eprintln('BEGIN literal')
	for _ in 0 .. 3 {
		assert literal(3) == 1
	}
	eprintln('END literal')
	eprintln('BEGIN local')
	for _ in 0 .. 3 {
		assert local(3) == 1
	}
	eprintln('END local')
	eprintln('BEGIN projected_local')
	for _ in 0 .. 3 {
		assert projected_local(3) == 1
	}
	eprintln('END projected_local')
	eprintln('BEGIN projected_literal')
	for _ in 0 .. 3 {
		assert projected_literal(3) == 3
	}
	eprintln('END projected_literal')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_literal_arg_that_callee_copies() {
	root := os.join_path(os.vtmp_dir(), 'autofree_literal_arg_map_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_literal_arg_map_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['map', 'literal', 'local', 'projected_local', 'projected_literal'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
