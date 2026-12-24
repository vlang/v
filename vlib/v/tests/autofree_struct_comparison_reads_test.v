import os

// With -autofree, a comparison of structs calls the `==` or `<` method of the struct.
// When that method only reads its operands, a function that compares fields of its
// parameter only reads the parameter, so the caller frees a temporary argument.
const autofree_struct_comparison_reads_source = "module main

struct Name {
	s string
}

fn (a Name) == (b Name) bool {
	return a.s == b.s
}

fn (a Name) < (b Name) bool {
	return a.s < b.s
}

struct Pair {
	a Name
	b Name
}

fn make(i int) Pair {
	return Pair{Name{'x'.repeat(i + 2)}, Name{'y'.repeat(i + 3)}}
}

fn read(p Pair) bool {
	return p.a.s.len < p.b.s.len
}

fn ne(p Pair) bool {
	return p.a != p.b
}

fn eq(p Pair) bool {
	return p.a == p.b
}

fn lt(p Pair) bool {
	return p.a < p.b
}

fn gt(p Pair) bool {
	return p.a > p.b
}

fn le(p Pair) bool {
	return p.a <= p.b
}

fn ge(p Pair) bool {
	return p.a >= p.b
}

fn main() {
	mut total := 0
	eprintln('BEGIN read')
	for i in 0 .. 3 {
		if read(make(i)) {
			total++
		}
	}
	eprintln('END read')
	eprintln('BEGIN ne')
	for i in 0 .. 3 {
		if ne(make(i)) {
			total++
		}
	}
	eprintln('END ne')
	eprintln('BEGIN eq')
	for i in 0 .. 3 {
		if eq(make(i)) {
			total++
		}
	}
	eprintln('END eq')
	eprintln('BEGIN lt')
	for i in 0 .. 3 {
		if lt(make(i)) {
			total++
		}
	}
	eprintln('END lt')
	eprintln('BEGIN gt')
	for i in 0 .. 3 {
		if gt(make(i)) {
			total++
		}
	}
	eprintln('END gt')
	eprintln('BEGIN le')
	for i in 0 .. 3 {
		if le(make(i)) {
			total++
		}
	}
	eprintln('END le')
	eprintln('BEGIN ge')
	for i in 0 .. 3 {
		if ge(make(i)) {
			total++
		}
	}
	eprintln('END ge')
	// Two of the three pairs are not equal, and x... < y... in all three.
	assert total == 12
	println('ok')
}
"

// The left operand selects the operator method. An alias of the struct can declare one
// that keeps an operand, even when the method of the struct only reads them.
const autofree_alias_comparison_keeps_source = "module main

__global last_eq = ''
__global last_lt = ''

struct Name {
	s string
}

fn (a Name) == (b Name) bool {
	return a.s == b.s
}

fn (a Name) < (b Name) bool {
	return a.s < b.s
}

type Alias = Name

fn (a Alias) == (b Alias) bool {
	unsafe {
		last_eq = b.s
	}
	return a.s == b.s
}

fn (a Alias) < (b Alias) bool {
	unsafe {
		last_lt = a.s
	}
	return a.s < b.s
}

struct Holder {
	a Name
}

fn make(i int) Holder {
	return Holder{Name{'x'.repeat(i + 30)}}
}

fn alias_eq(h Holder) bool {
	k := Alias(Name{'k'})
	return k == h.a
}

fn alias_gt(h Holder) bool {
	k := Alias(Name{'k'})
	return k > h.a
}

fn main() {
	// A temporary is freed at the end of the loop body that creates it.
	eprintln('BEGIN alias_eq')
	for i in 0 .. 1 {
		if alias_eq(make(i)) {
			println('unexpected')
		}
	}
	eprintln('END alias_eq')
	assert last_eq == 'xxxxxxxxxxxxxxxxxxxxxxxxxxxxxx'
	eprintln('BEGIN alias_gt')
	for i in 1 .. 2 {
		if alias_gt(make(i)) {
			println('unexpected')
		}
	}
	eprintln('END alias_gt')
	assert last_lt == 'xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_struct_comparison_reads() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_comparison_reads_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_comparison_reads_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['read', 'ne', 'eq', 'lt', 'gt', 'le', 'ge'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_alias_comparison_keeps_operand() {
	root := os.join_path(os.vtmp_dir(), 'autofree_alias_comparison_keeps_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_alias_comparison_keeps_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-enable-globals', '-d', 'trace_free', '-d', 'trace_malloc', '-d',
			'trace_vcalloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		assert !out.output.contains('unexpected'), out.output
		for name in ['alias_eq', 'alias_gt'] {
			r := region(out.output, name)
			assert r.contains('malloc'), out.output
			// `last_eq` or `last_lt` still names the string of the argument.
			assert r.count('free ptr:') == 0, '${jobs} ${name}: ${out.output}'
		}
	}
}
