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
	ok := os.exec([@VEXE, 'run', src])
	assert ok.exit_code == 0, ok.output

	frame_program := '${frame}fn main() { ${frame_check} }\n'
	os.write_file(src, frame_program.replace('b.len++', 'b.cap++'))!
	bad := os.exec([@VEXE, '-check', src])
	assert bad.exit_code != 0 && bad.output.contains('outside modifies clause'), bad.output
	os.write_file(src, frame_program.replace('b.len++', 'mut n := b.len n++ b.len = n'))!
	local := os.exec([@VEXE, 'run', src])
	assert local.exit_code == 0, local.output
	for write in ['other[0] = 3', 'other << 3', 'allowed[0], other[0] = 1, 2'] {
		os.write_file(src, 'fn change(mut allowed []int, mut other []int) modifies allowed { ${write} }\nfn main() {}')!
		blocked := os.exec([@VEXE, '-check', src])
		assert blocked.exit_code != 0 && blocked.output.contains('outside modifies clause'), blocked.output
	}
	solver := os.find_abs_path_of_executable('z3') or { return }
	os.write_file(src, frame_program.replace('assert b.len == 1', ''))!
	snapshot := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, src])
	assert snapshot.exit_code == 0 && snapshot.output.contains('old(b.len)'), snapshot.output
	os.write_file(src, '${contract}fn main() { ${contract_check} }\n')!
	result := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, src])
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
	for invalid in [false, true] {
		os.write_file(src, if invalid { source.replace('value: 9', 'value: 10') } else { source })!
		run := os.exec([@VEXE, 'run', src])
		if invalid {
			assert run.exit_code != 0 && run.output.contains('requires contract failed'), run.output
		} else {
			assert run.exit_code == 0, run.output
		}
		if solver := os.find_abs_path_of_executable('z3') {
			proof := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, src])
			assert proof.exit_code == int(invalid), proof.output
			assert proof.output.contains('precondition of'), proof.output
		}
	}
}
