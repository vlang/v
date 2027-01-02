import os

// A call of a function literal in a local gives a new string, as a call of a function does.
const autofree_local_fn_literal_result_source = "struct Person {
	names []string
}

const word = 'w'.repeat(3)

fn literal(n int) {
	text := fn (i int) string {
		return 'b\${i}\${i}'
	}
	s := text(n)
	assert s == 'b33'
}

fn captured(n int) {
	text := fn [n] (i int) string {
		x := 'a\${n}'
		return x + '\${i}'
	}
	s := text(4)
	assert s == 'a34'
}

fn words(n int) {
	list := fn (i int) []string {
		return ['x'.repeat(i), 'y'.repeat(i)]
	}
	l := list(n)
	assert l[1] == 'yyy'
}

fn argument(n int) {
	s := 'q'.repeat(n)
	same := fn (v string) string {
		return v
	}
	t := same(s)
	assert t == s
}

fn constant() {
	get := fn () string {
		return word
	}
	s := get()
	assert s == word
}

fn optional(n int) {
	text := fn (i int) ?string {
		if i > 5 {
			return none
		}
		return 'o\${i}'
	}
	s := text(n) or { 'none' }
	t := text(n + 9) or { 'none' }
	assert s == 'o3' && t == 'none'
}

// These return storage that the closure or the argument keeps.
fn kept(n int) string {
	names := ['x'.repeat(n), 'y'.repeat(n)]
	all := fn [names] () []string {
		return names
	}
	one := fn [names] (i int) string {
		return names[i]
	}
	field := fn (p Person) []string {
		return p.names
	}
	p := Person{names.clone()}
	a := all()
	b := all()
	c := one(0)
	d := field(p)
	return '\${a.len} \${b.len} \${c} \${d.len} \${names.len} \${p.names.len}'
}

fn main() {
	eprintln('BEGIN literal')
	literal(3)
	eprintln('END literal')
	captured(3)
	eprintln('BEGIN words')
	words(3)
	eprintln('END words')
	eprintln('BEGIN argument')
	argument(3)
	eprintln('END argument')
	eprintln('BEGIN constant')
	constant()
	eprintln('END constant')
	eprintln('BEGIN optional')
	optional(3)
	eprintln('END optional')
	assert kept(2) == '2 2 xx 2 2 2'
	assert word == 'www'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_local_fn_literal_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_local_fn_literal_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_local_fn_literal_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['literal', 'words', 'argument', 'constant', 'optional'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
