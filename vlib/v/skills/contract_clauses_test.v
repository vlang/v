module main

import os

// Inputs stay read-only while commands run. Join all workers before checking results or removing files.
fn run_contract_examples(commands [][]string) []os.Result {
	mut workers := []thread os.Result{}
	for args in commands {
		workers << spawn os.exec([@VEXE, ...args])
	}
	return workers.wait()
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
	mut commands := [['-nocache', 'run', src], ['-nocache', 'run', local_path]]
	solver := os.find_abs_path_of_executable('z3') or { '' }
	if solver != '' {
		snapshot := os.join_path(dir, 'snapshot.v')
		os.write_file(snapshot, frame_program.replace('assert b.len == 1', ''))!
		recursive := os.join_path(dir, 'recursive.v')
		os.write_file(recursive, '${contract}fn main() { ${contract_check} }\n')!
		for path in [snapshot, recursive] {
			commands << ['-no-prod-options', 'verify', '--solver', solver, path]
		}
	}
	results := run_contract_examples(commands)
	assert results[0].exit_code == 0, results[0].output
	assert results[1].exit_code == 0, results[1].output
	if solver != '' {
		snapshot := results[2]
		result := results[3]
		assert snapshot.exit_code == 0 && snapshot.output.contains('old(b.len)'), snapshot.output
		assert result.exit_code == 0 && result.output.contains('recursive call decreases `n`'), result.output
	}

	os.write_file(src, frame_program.replace('b.len++', 'b.cap++'))!
	mut checks := [['-check', src]]
	for i, write in ['other[0] = 3', 'other << 3', 'allowed[0], other[0] = 1, 2'] {
		path := os.join_path(dir, 'write_${i}.v')
		os.write_file(path, 'fn change(mut allowed []int, mut other []int) modifies allowed { ${write} }\nfn main() {}')!
		checks << ['-check', path]
	}
	for i, blocked in run_contract_examples(checks) {
		assert blocked.exit_code != 0 && blocked.output.contains('outside modifies clause'), '${checks[i]}: ${blocked.output}'
	}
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
	free_path := os.join_path(dir, 'free.v')
	os.write_file(free_path, free)!
	invalid := os.join_path(dir, 'invalid.v')
	os.write_file(src, source)!
	os.write_file(invalid, source.replace('value: 9', 'value: 10'))!
	mut commands := [['-check', free_path], ['-nocache', 'run', src], ['-nocache', 'run', invalid]]
	solver := os.find_abs_path_of_executable('z3') or { '' }
	if solver != '' {
		for path in [src, invalid] {
			commands << ['-no-prod-options', 'verify', '--solver', solver, path]
		}
	}
	results := run_contract_examples(commands)
	assert results[0].exit_code == 0, results[0].output
	valid_run := results[1]
	invalid_run := results[2]
	assert valid_run.exit_code == 0, valid_run.output
	assert invalid_run.exit_code != 0 && invalid_run.output.contains('requires contract failed'), invalid_run.output
	if solver != '' {
		valid_proof := results[3]
		invalid_proof := results[4]
		assert valid_proof.exit_code == 0, valid_proof.output
		assert valid_proof.output.contains('precondition of'), valid_proof.output
		assert invalid_proof.exit_code == 1, invalid_proof.output
		assert invalid_proof.output.contains('precondition of'), invalid_proof.output
	}
}

fn test_mutable_call_preserves_unwritten_fields_and_applies_postconditions() ! {
	solver := os.find_abs_path_of_executable('z3') or { return }
	dir := os.join_path(os.vtmp_dir(), 'frame_effects_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := 'struct Count {
mut:
 n int
 cap int
}
fn (mut c Count) step()
 requires c.n < 10
 modifies c.n
 ensures c.n == old(c.n) + 1
{
 c.n++
}
fn main(){
 mut c := Count{n: 3, cap: 9}
 c.step()
 c.step()
 assert c.n == 5
 assert c.cap == 9
}'
	free := source.replace('fn (mut c Count) step()', 'fn step(mut c Count)').replace('c.step()', 'step(mut c)')
	partial := source.replace('ensures c.n == old(c.n) + 1', '').replace('requires c.n < 10', '').replace('c.n++', 'c.n = 5')
	mut commands := [][]string{}
	for i, example in [source, free, source.replace('c.n == 5', 'c.n == 4'),
		partial.replace('c.n == 5', 'c.n == 3'), partial.replace('assert c.n == 5', ''),
		source.replace('c.n++', 'c.n = 0')] {
		path := os.join_path(dir, 'case_${i}.v')
		os.write_file(path, example)!
		commands << ['-no-prod-options', 'verify', '--solver', solver, path]
	}
	for i, result in run_contract_examples(commands) {
		assert result.exit_code == int(i in [2, 3, 5]), 'case ${i}: ${result.output}'
		if i in [0, 1, 4] {
			assert result.output.contains('proved assertion: assert c.cap == 9'), result.output
		}
	}
}
