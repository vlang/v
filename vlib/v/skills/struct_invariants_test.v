module main

import os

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
	os.write_file(src, source)!
	ok := os.exec([@VEXE, 'run', src])
	assert ok.exit_code == 0, ok.output
	os.write_file(src, source.replace('lo:1', 'lo:4'))!
	bad := os.exec([@VEXE, '-check', src])
	assert bad.exit_code != 0 && bad.output.contains('literal violates invariant'), bad.output
	for invalid in [source.replace('set(2)', 'set(4)'), source.replace('lo:1', 'lo:int(4)')] {
		os.write_file(src, invalid)!
		failed := os.exec([@VEXE, 'run', src])
		assert failed.exit_code != 0 && failed.output.contains('type invariant failed'), failed.output
	}
	for body in ['s.lo = 4\ns.set(2)', 'break_order(mut s)'] {
		input := source.replace('s.set(2)', body) + '\nfn break_order(mut s Span) { s.lo = 4 }\n'
		os.write_file(src, input)!
		failed := os.exec([@VEXE, 'run', src])
		assert failed.exit_code != 0 && failed.output.contains('type invariant failed'), failed.output
	}
	solver := os.find_abs_path_of_executable('z3') or { return }
	for predicate in ['invariant', 'static_predicate', 'dynamic_predicate'] {
		os.write_file(src, 'module sample
struct Span {
 lo int
 hi int
} ${predicate} lo <= hi
fn ordered(s Span) { assert s.lo <= s.hi }
fn bad(n int) Span { return Span{lo: n,hi: 1} }
')!
		proof := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, src])
		assert proof.exit_code == 1 && proof.output.contains('proved assertion') && proof.output.contains('invariant of Span'), proof.output
	}
}
