import os

// With -autofree, a new string that is the needle of an array search, such as
// `names.contains(new_name())` or `new_name() in names`, is freed after the search.
const autofree_array_search_argument_source = "import os
fn mk(n int) string { return 'k'.repeat(n) }
fn list(n int) ![]string { if n > 100 { return error('big') } return ['a', mk(n)] }
fn inres(n int, m int) !bool { return mk(n) in list(m)! }
fn both(n int, names []string) bool { return n > 2 && names.contains(mk(n)) }
fn early(n int, names []string) bool { if names.contains(mk(n)) { return true } return mk(n + 1) in names }
fn main() {
	n := os.args.len + 5
	names := ['a', mk(n)]
	fixed := ['a', mk(n)]!
	path := 'x/' + 'kkkkkk'
	mut t := 0
	eprintln('BEGIN contains')
	for _ in 0 .. 3 { if names.contains(mk(n)) { t++ } }
	eprintln('END contains')
	eprintln('BEGIN in')
	for _ in 0 .. 3 { if mk(n) in names { t++ } }
	eprintln('END in')
	eprintln('BEGIN notin')
	for _ in 0 .. 3 { if mk(n + 1) !in names { t++ } }
	eprintln('END notin')
	eprintln('BEGIN index')
	for _ in 0 .. 3 { if names.index(mk(n)) == 1 { t++ } }
	eprintln('END index')
	eprintln('BEGIN last')
	for _ in 0 .. 3 { if names.last_index(mk(n)) == 1 { t++ } }
	eprintln('END last')
	eprintln('BEGIN interp')
	for _ in 0 .. 3 { if names.contains('k\${n}') == false { t++ } }
	eprintln('END interp')
	eprintln('BEGIN plus')
	for _ in 0 .. 3 { if ('k' + mk(n - 1)) in names { t++ } }
	eprintln('END plus')
	eprintln('BEGIN fixin')
	for _ in 0 .. 3 { if mk(n) in fixed { t++ } }
	eprintln('END fixin')
	eprintln('BEGIN base')
	for _ in 0 .. 3 { if names.contains(os.base(path)) { t++ } }
	eprintln('END base')
	eprintln('BEGIN ident')
	for _ in 0 .. 3 { if path !in names { t++ } }
	eprintln('END ident')
	eprintln('BEGIN elem')
	for _ in 0 .. 3 { if names[1] in names { t++ } }
	eprintln('END elem')
	eprintln('BEGIN and')
	for _ in 0 .. 3 { if both(n, names) { t++ } }
	eprintln('END and')
	eprintln('BEGIN early')
	for _ in 0 .. 3 { if early(n, names) { t++ } }
	eprintln('END early')
	eprintln('BEGIN inerr')
	for _ in 0 .. 3 { if !(inres(n, 200) or { false }) { t++ } }
	eprintln('END inerr')
	for mk(t) !in names { t-- if t < 0 { break } }
	assert names[1] == mk(n)
	assert path == 'x/kkkkkk'
	assert mk(n) in names
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_search_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_search_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_search_argument_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['contains', 'in', 'notin', 'index', 'last', 'interp', 'plus', 'fixin', 'base',
			'and', 'early', 'inerr'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
