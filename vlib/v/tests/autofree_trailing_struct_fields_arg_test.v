import os

// With -autofree, the caller frees the new values that it puts in the trailing struct fields of a
// call, such as `f(name: 'a'.repeat(n))`, as it does for `f(Options{name: 'a'.repeat(n)})`.
const autofree_trailing_struct_fields_arg_source = "import os

@[params]
struct Options {
	name  string
	items []string
	code  int = 3
	sep   string = ', '
}

struct Keep {
mut:
	name    string
	options Options
	trace   []string
}

fn size(o Options) int {
	return o.name.len + o.items.len + o.code + o.sep.len
}

fn title(prefix string, o Options) string {
	return prefix + o.name + o.sep
}

fn (k Keep) matches(o Options) bool {
	return k.name == o.name
}

fn count[T](value T, o Options) int {
	return o.name.len + o.items.len
}

fn (mut k Keep) keep_name(o Options) {
	k.name = o.name
}

fn (mut k Keep) keep_all(o Options) {
	k.options = o
}

fn name_of(o Options) string {
	return o.name
}

fn items_of(o Options) []string {
	return o.items
}

fn (mut k Keep) note(s string) string {
	k.trace << s
	return s.repeat(3)
}

fn main() {
	n := os.args.len + 20
	mut k := Keep{}
	mut total := 0
	eprintln('BEGIN function')
	for _ in 0 .. 3 {
		total += size(name: 'a'.repeat(n), items: ['b'.repeat(n)])
	}
	eprintln('END function')
	eprintln('BEGIN result')
	for _ in 0 .. 3 {
		s := title('x', name: 'a'.repeat(n), sep: 'b'.repeat(2))
		total += s.len
	}
	eprintln('END result')
	eprintln('BEGIN method')
	for _ in 0 .. 3 {
		if k.matches(name: 'a'.repeat(n)) {
			total++
		}
	}
	eprintln('END method')
	eprintln('BEGIN generic')
	for _ in 0 .. 3 {
		total += count(total, name: 'a'.repeat(n), items: ['b'.repeat(n)])
	}
	eprintln('END generic')
	eprintln('BEGIN some')
	for _ in 0 .. 3 {
		text := 'c'.repeat(n)
		total += size(name: text, sep: 'b'.repeat(2))
	}
	eprintln('END some')
	total += count('x', name: 'a'.repeat(n))
	k.keep_name(name: 'k'.repeat(n))
	k.keep_all(name: 'o'.repeat(n), items: ['i'.repeat(n)])
	name := name_of(name: 'n'.repeat(n))
	items := items_of(items: ['m'.repeat(n)])
	local := 'l'.repeat(n)
	total += size(name: local)
	total += size(name: k.note('1'), sep: k.note('2'))
	mut other := []string{}
	for i in 0 .. 60 {
		other << 'q'.repeat(n - 1 + i % 3)
	}
	assert k.name == 'k'.repeat(n) && k.options.name == 'o'.repeat(n)
	assert k.options.items == ['i'.repeat(n)]
	assert name == 'n'.repeat(n) && items == ['m'.repeat(n)] && local == 'l'.repeat(n)
	assert k.trace == ['1', '2']
	assert total == 353, total.str()
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_trailing_struct_fields_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_trailing_struct_fields_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_trailing_struct_fields_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['function', 'result', 'method', 'generic', 'some'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
