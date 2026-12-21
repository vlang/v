module main

import arrays.parallel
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
	mut programs := [
		source,
		source.replace('set(2)', 'set(4)'),
		source.replace('lo:1', 'lo:int(4)'),
	]
	for body in ['s.lo = 4\ns.set(2)', 'break_order(mut s)'] {
		programs << source.replace('s.set(2)', body) + '\nfn break_order(mut s Span) { s.lo = 4 }\n'
	}
	// Queue proofs first so the verifier can build while the other cases run.
	mut commands := span_proof_commands(dir)!
	proof_count := commands.len
	os.write_file(src, source.replace('lo:1', 'lo:4'))!
	commands << [@VEXE, '-check', src]
	for i, program in programs {
		path := os.join_path(dir, 'span_${i}.v')
		os.write_file(path, program)!
		commands << [@VEXE, 'run', path]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	runs := results[proof_count + 1..]
	assert runs[0].exit_code == 0, runs[0].output
	for failed in runs[1..] {
		assert failed.exit_code != 0 && failed.output.contains('type invariant failed'), failed.output
	}
	bad := results[proof_count]
	assert bad.exit_code != 0 && bad.output.contains('literal violates invariant'), bad.output
	for proof in results[..proof_count] {
		assert proof.exit_code == 1, proof.output
		assert proof.output.count('proved assertion') == 3, proof.output
		assert proof.output.contains('invariant of Span: return s can fail in `broken`'), proof.output
		assert proof.output.contains('can fail in `bad`'), proof.output
	}
}

fn span_proof_commands(dir string) ![][]string {
	solver := os.find_abs_path_of_executable('z3') or { return [][]string{} }
	mut commands := [][]string{}
	for predicate in ['invariant', 'static_predicate', 'dynamic_predicate'] {
		path := os.join_path(dir, '${predicate}.v')
		os.write_file(path, 'module sample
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
')!
		commands << [@VEXE, '-no-prod-options', 'verify', '--solver', solver, path]
	}
	return commands
}
