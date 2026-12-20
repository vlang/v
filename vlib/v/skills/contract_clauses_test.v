module main

import os

fn test_contract_clauses() ! {
	dir := os.join_path(os.vtmp_dir(), 'clause_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'main.v')
	frame := 'struct Box {
mut:
 len int
 cap int
}
fn (mut b Box) advance() modifies b.len ensures b.len >= old(b.len) { if b.len < 10 { b.len++ } }
fn main(){ mut b := Box{} b.advance() assert b.len == 1 }
'
	contract := 'fn countdown(k int, n int) int
 decreases n
 requires n >= 0
 ensures result == old(k)
{
 if n == 0 {return k}
 return countdown(k,n-1)
}
fn main() {assert countdown(3,4) == 3}
'
	for example in [frame, contract] {
		os.write_file(src, example)!
		ok := os.exec([@VEXE, 'run', src])
		assert ok.exit_code == 0, ok.output
	}
	os.write_file(src, frame.replace('b.len++', 'b.cap++'))!
	bad := os.exec([@VEXE, '-check', src])
	assert bad.exit_code != 0 && bad.output.contains('outside modifies clause'), bad.output
	solver := os.find_abs_path_of_executable('z3') or { return }
	os.write_file(src, frame.replace('assert b.len == 1', ''))!
	snapshot := os.exec([@VEXE, 'verify', '--solver', solver, src])
	assert snapshot.exit_code == 0 && snapshot.output.contains('old(b.len)'), snapshot.output
	os.write_file(src, contract)!
	result := os.exec([@VEXE, 'verify', '--solver', solver, src])
	assert result.exit_code == 0 && result.output.contains('recursive call decreases `n`'), result.output
}
