module main

import os

// Finish writing all inputs before starting workers, and join them before reusing the paths.
fn run_span_cases(dir string, args []string, sources []string) ![]os.Result {
	mut paths := []string{}
	for i, source in sources {
		path := os.join_path(dir, 'span_${i}.v')
		os.write_file(path, source)!
		paths << path
	}
	mut workers := []thread os.Result{}
	for path in paths {
		workers << spawn os.exec([@VEXE, ...args, path])
	}
	return workers.wait()
}

fn test_span_invariant() ! {
	dir := os.join_path(os.vtmp_dir(), 'span_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'span.v')
	source := 'struct Span {
mut:
 lo int
 hi int
} invariant lo <= hi
pub fn (mut s Span) set(n int) { s.lo = n }
fn main(){
 mut s := Span{lo:1,hi:3}
 s.set(2)
 println(s.lo)
}
'
	runs := run_span_cases(dir, ['run'], [
		source,
		source.replace('set(2)', 'set(4)'),
		source.replace('lo:1', 'lo:int(4)'),
	])!
	assert runs[0].exit_code == 0, runs[0].output
	for failed in runs[1..] {
		assert failed.exit_code != 0 && failed.output.contains('type invariant failed'), failed.output
	}
	os.write_file(src, source.replace('lo:1', 'lo:4'))!
	bad := os.exec([@VEXE, '-check', src])
	assert bad.exit_code != 0 && bad.output.contains('literal violates invariant'), bad.output
	mut mutations := []string{}
	for body in ['s.lo = 4\ns.set(2)', 'break_order(mut s)'] {
		mutations << source.replace('s.set(2)', body) + '\nfn break_order(mut s Span) { s.lo = 4 }\n'
	}
	for failed in run_span_cases(dir, ['run'], mutations)! {
		assert failed.exit_code != 0 && failed.output.contains('type invariant failed'), failed.output
	}
	solver := os.find_abs_path_of_executable('z3') or { return }
	mut predicates := []string{}
	for predicate in ['invariant', 'static_predicate', 'dynamic_predicate'] {
		predicates << 'module sample
struct Span {
mut:
 lo int
 hi int
} ${predicate} lo <= hi
fn identity(s Span) Span { return s }
fn reset(mut s Span) { s.lo = 0
 s.hi = 1 }
fn ordered(s Span) {
 assert s.lo <= s.hi
 mut copy := identity(s)
 assert copy.lo <= copy.hi
 reset(mut copy)
 assert copy.lo <= copy.hi
}
fn broken() Span {
 mut s := Span{lo: 1, hi: 2}
 s.lo = 3
 return s
}
fn bad(n int) Span { return Span{lo: n,hi: 1} }
'
	}
	for proof in run_span_cases(dir, ['-no-prod-options', 'verify', '--solver', solver], predicates)! {
		assert proof.exit_code == 1, proof.output
		assert proof.output.count('proved assertion') == 3, proof.output
		assert proof.output.contains('invariant of Span: return s can fail in `broken`'), proof.output
		assert proof.output.contains('can fail in `bad`'), proof.output
	}
}
