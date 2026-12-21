module main

import os

fn run_contract_pair(args []string, first string, second string) (os.Result, os.Result) {
	worker := spawn os.exec([@VEXE, ...args, first])
	result := os.exec([@VEXE, ...args, second])
	return worker.wait(), result
}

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
'
	frame_check := 'mut b := Box{} b.advance() assert b.len == 1'
	contract := 'fn countdown(k int, n int) int
 decreases n
 requires n >= 0
 ensures result == old(k)
{
 if n == 0 {return k}
 return countdown(k,n-1)
}
'
	contract_check := 'assert countdown(3,4) == 3'
	os.write_file(src, '${frame}${contract}fn main() {
${frame_check}
${contract_check}
}
')!
	frame_program := '${frame}fn main() { ${frame_check} }\n'
	local_path := os.join_path(dir, 'local.v')
	os.write_file(local_path, frame_program.replace('b.len++', 'mut n := b.len n++ b.len = n'))!
	ok, local := run_contract_pair(['run'], src, local_path)
	assert ok.exit_code == 0, ok.output
	assert local.exit_code == 0, local.output

	os.write_file(src, frame_program.replace('b.len++', 'b.cap++'))!
	bad := os.exec([@VEXE, '-check', src])
	assert bad.exit_code != 0 && bad.output.contains('outside modifies clause'), bad.output
	for write in ['other[0] = 3', 'other << 3', 'allowed[0], other[0] = 1, 2'] {
		os.write_file(src, 'fn change(mut allowed []int, mut other []int) modifies allowed { ${write} }\nfn main() {}')!
		blocked := os.exec([@VEXE, '-check', src])
		assert blocked.exit_code != 0 && blocked.output.contains('outside modifies clause'), blocked.output
	}
	solver := os.find_abs_path_of_executable('z3') or { return }
	os.write_file(src, frame_program.replace('assert b.len == 1', ''))!
	recursive := os.join_path(dir, 'recursive.v')
	os.write_file(recursive, '${contract}fn main() { ${contract_check} }\n')!
	snapshot, result := run_contract_pair(['-no-prod-options', 'verify', '--solver', solver], src, recursive)
	assert snapshot.exit_code == 0 && snapshot.output.contains('old(b.len)'), snapshot.output
	assert result.exit_code == 0 && result.output.contains('recursive call decreases `n`'), result.output
}

fn test_framed_method_precondition() ! {
	dir := os.join_path(os.vtmp_dir(), 'frame_requires_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'main.v')
	source := 'struct Counter {
mut:
 value int
}
fn (mut c Counter) next()
 requires c.value < 10
 modifies c.value
 ensures c.value == old(c.value) + 1
{
 c.value++
}
fn main() {
 mut c := Counter{value: 9}
 c.next()
}'
	free := source.replace('fn (mut c Counter) next()', 'fn next(mut c Counter)').replace('c.next()', 'next(mut c)')
	os.write_file(src, free)!
	checked := os.exec([@VEXE, '-check', src])
	assert checked.exit_code == 0, checked.output
	invalid := os.join_path(dir, 'invalid.v')
	os.write_file(src, source)!
	os.write_file(invalid, source.replace('value: 9', 'value: 10'))!
	valid_run, invalid_run := run_contract_pair(['run'], src, invalid)
	assert valid_run.exit_code == 0, valid_run.output
	assert invalid_run.exit_code != 0 && invalid_run.output.contains('requires contract failed'), invalid_run.output
	if solver := os.find_abs_path_of_executable('z3') {
		valid_proof, invalid_proof := run_contract_pair(['-no-prod-options', 'verify', '--solver',
			solver], src, invalid)
		assert valid_proof.exit_code == 0, valid_proof.output
		assert valid_proof.output.contains('precondition of'), valid_proof.output
		assert invalid_proof.exit_code == 1, invalid_proof.output
		assert invalid_proof.output.contains('precondition of'), invalid_proof.output
	}
}
