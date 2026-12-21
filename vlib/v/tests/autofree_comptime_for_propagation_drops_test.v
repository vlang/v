import os

// The checker records no drops for the `!`, `return`, loops and scopes of a `$for` body
// (it checks a `.fields` body once, a `.values` body not at all). The unrolled iterations
// must not take the drops that the checker recorded for the code after the `$for`.
const autofree_comptime_for_propagation_drops_source = "module main

enum Kind {
	one
	two
}

struct S {
	a int
	b string
}

fn check(k Kind) ! {
	if k == .two && k != .two {
		return error('two')
	}
}

fn run() !int {
	\$for k in Kind.values {
		check(k.value)!
	}
	mut n := 0
	for name in ['a', 'b'] {
		features := [name.repeat(2)]
		check(.one)!
		n += features.len
	}
	return n
}

fn scopes(flag bool, size int) !int {
	\$for k in Kind.values {
		if flag {
			check(k.value)!
		}
	}
	mut n := 0
	if flag {
		label := 'x'.repeat(size)
		n = label.len
	}
	return n
}

fn fields(n int) !int {
	s := 'x'.repeat(n)
	\$for field in S.fields {
		t := 'y'.repeat(n)
		check(if t.len > 0 { Kind.one } else { Kind.two })!
		if n > 100 {
			return error('big')
		}
		for i in 0 .. 2 {
			u := 'z'.repeat(i + 1)
			if u.len > 5 {
				break
			}
		}
	}
	mut total := s.len
	for i in 0 .. 3 {
		w := 'w'.repeat(i + 1)
		check(if w.len > 0 { Kind.one } else { Kind.two })!
		total += w.len
	}
	if n > 1 {
		q := 'q'.repeat(n)
		check(if q.len > 0 { Kind.one } else { Kind.two })!
		total += q.len
	}
	return total
}

fn main() {
	for _ in 0 .. 3 {
		assert fields(3)! == 12
	}
	assert (fields(200) or { -1 }) == -1
	eprintln('BEGIN loop')
	for _ in 0 .. 3 {
		assert run()! == 2
	}
	eprintln('END loop')
	eprintln('BEGIN scope')
	for _ in 0 .. 3 {
		assert scopes(true, 3)! == 3
	}
	eprintln('END scope')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_comptime_for_keeps_drop_records_in_step() {
	root := os.join_path(os.vtmp_dir(), 'autofree_comptime_for_propagation_drops_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_comptime_for_propagation_drops_source) or { panic(err) }
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('ok'), out.output
	for name in ['loop', 'scope'] {
		r := region(out.output, name)
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan')).len
		assert allocs > 0, out.output
		assert r.count('free ptr:') == allocs, '${name}: ${out.output}'
	}
}
