import os

// With -autofree, a struct literal copies a by-value parameter whose type has its own
// `free()` and `clone()`. So a function that returns it gives a new value, and a field of
// that call result is cloned before the result is freed.
const autofree_custom_drop_param_field_source = "module main

struct Digits {
mut:
	s string
}

fn (d Digits) clone() Digits {
	return Digits{d.s.clone()}
}

@[unsafe]
fn (mut d Digits) free() {
	unsafe { d.s.free() }
}

fn digits(n int) Digits {
	return Digits{'9'.repeat(n)}
}

struct Num {
	numerator   Digits
	denominator Digits
}

fn new_num(n Digits, d Digits) Num {
	return Num{n, d}
}

fn (n Num) scale(d Digits) Num {
	numerator := digits(n.numerator.s.len + d.s.len)
	return new_num(numerator, d)
}

fn scaled(n Num, d Digits) Digits {
	return n.scale(d).numerator
}

fn main() {
	n := Num{digits(3), digits(2)}
	d := digits(4)
	eprintln('BEGIN field')
	for _ in 0 .. 3 {
		r := scaled(n, d)
		ok := r.s.len == 7
		assert ok
	}
	eprintln('END field')
	assert n.numerator.s == '999'
	assert d.s == '9999'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_custom_drop_param_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_drop_param_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_drop_param_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
