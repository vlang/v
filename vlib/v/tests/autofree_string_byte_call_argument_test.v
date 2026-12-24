import os

// With -autofree, a function that only passes a byte of its string parameter by value to
// another function, as in `s[0].is_digit()`, does not keep the string. The caller frees it.
const autofree_string_byte_call_argument_source = "import os
fn digit(s string) bool { return s[0].is_digit() }
fn branch(s string) bool { ok := match s.len { 1 { s[0].is_digit() } else { s[0] == `+` } } return ok }
fn loop(s string) bool { for i in 0 .. s.len { if s[i] != `k` { return false } } return true }
fn compare(s string, p string) bool { ok := s[0] == p[0] || s[0] == `-` return ok }
fn matched(s string) bool { x := match s[0] { `k` { true } else { false } } return x }
fn above(c u8, k int) bool { return c > 47 && k > 0 }
fn argument(s string) bool { return above(s[0], 1) }
fn (v Vl) has(c u8) bool { return v.n > int(c) }
fn method_argument(s string) bool { v := Vl{n: 1} return v.has(s[1]) }
fn paren(s string) bool { return (s[0]).is_digit() || s[1].is_letter() }
fn mk(n int) string { return 'k'.repeat(n) }
struct Vl { n int }
fn tail(s string) bool { return s.len > 3 && branch(s[s.len - 3..]) }
fn main() {
	n := os.args.len + 5
	s := mk(n)
	mut t := 0
	eprintln('BEGIN digit')
	for _ in 0 .. 3 { if digit(mk(n)) { t++ } }
	eprintln('END digit')
	eprintln('BEGIN branch')
	for _ in 0 .. 3 { if branch(mk(n)) { t++ } }
	eprintln('END branch')
	eprintln('BEGIN loop')
	for _ in 0 .. 3 { if loop(mk(n)) { t++ } }
	eprintln('END loop')
	eprintln('BEGIN compare')
	for _ in 0 .. 3 { if compare(mk(n), 'a') { t++ } }
	eprintln('END compare')
	eprintln('BEGIN matched')
	for _ in 0 .. 3 { if matched(mk(n)) { t++ } }
	eprintln('END matched')
	eprintln('BEGIN tail')
	for _ in 0 .. 3 { if tail(s) { t++ } }
	eprintln('END tail')
	eprintln('BEGIN argument')
	for _ in 0 .. 3 { if argument(mk(n)) { t++ } }
	eprintln('END argument')
	eprintln('BEGIN method_argument')
	for _ in 0 .. 3 { if method_argument(mk(n)) { t++ } }
	eprintln('END method_argument')
	eprintln('BEGIN paren')
	for _ in 0 .. 3 { if paren(mk(n)) { t++ } }
	eprintln('END paren')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_string_byte_call_argument() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_byte_call_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_byte_call_argument_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['digit', 'branch', 'loop', 'compare', 'matched', 'argument', 'method_argument',
			'paren', 'tail'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
