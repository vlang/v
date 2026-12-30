import os

// The mapper of a `map` in a returned chain can use a local of the function.
const autofree_map_local_call_source = "struct Namer {
	prefix string
}

fn (n Namer) name(i int) string {
	return n.prefix + i.str()
}

fn method(n int) string {
	namer := Namer{'x'.repeat(n)}
	return [1, 2].map(namer.name(it)).join('-')
}

fn chain(n int) string {
	double := fn (i int) int {
		return i * 2
	}
	return [1, 2, n].map(double(it)).map(it.str()).join('-')
}

fn filtered(n int) string {
	is_big := fn (i int) bool {
		return i > 1
	}
	return [1, 2, n].filter(is_big(it)).map(it.str()).join('-')
}

fn literal(n int) string {
	text := fn (i int) string {
		return 'g\${i}'
	}
	return [1, n].map(text(it)).join('-')
}

fn plus(n int) string {
	text := fn [n] (i int) string {
		return 'g\${i + n}'
	}
	return [1, 2].map(text(it) + '!').join('-')
}

fn param(text fn (int) string) string {
	return [1, 2].map(text(it)).join('-')
}

fn nested(n int) string {
	text := fn (i int) string {
		return 'n\${i}'
	}
	return [[1, 2], [n]].map(it.map(text(it)).join('+')).join('-')
}

fn value(n int) string {
	text := fn (i int) string {
		return 'd\${i}'
	}
	return [1, n].map(text).join('-')
}

fn check_method() {
	s := method(2)
	assert s == 'xx1-xx2'
}

fn check_chain() {
	s := chain(3)
	assert s == '2-4-6'
}

fn check_filtered() {
	s := filtered(3)
	assert s == '2-3'
}

fn main() {
	eprintln('BEGIN method')
	check_method()
	eprintln('END method')
	eprintln('BEGIN chain')
	check_chain()
	eprintln('END chain')
	eprintln('BEGIN filtered')
	check_filtered()
	eprintln('END filtered')
	assert literal(3) == 'g1-g3'
	assert plus(3) == 'g4!-g5!'
	assert param(fn (i int) string { return 'p\${i}' }) == 'p1-p2'
	assert nested(3) == 'n1+n2-n3'
	assert value(3) == 'd1-d3'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_map_local_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_local_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_local_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['method', 'chain', 'filtered'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
