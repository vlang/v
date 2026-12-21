module main

import os

fn test_range_array_proofs_across_files() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'skill_range_arrays_${os.getpid()}')
	valid := os.join_path(root, 'valid')
	invalid := os.join_path(root, 'invalid')
	os.mkdir_all(valid)!
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(invalid)!
	defs := 'module sample
type Slot = int in 1..8
type Percent = int in 0..100
fn half(p Percent) {
	high := match p {
		0 ... 49 { false }
		50 ... 100 { true }
	}
	assert high == (p >= 50)
}
fn relay(xs []Slot) []Slot { return xs }
fn consume(mut xs []Slot) {}
fn inspect_slots(xs []Slot) {
	if xs.len > 0 { assert xs[0] >= 1 && xs[0] <= 8 }
}
'
	for dir in [valid, invalid] {
		os.write_file(os.join_path(dir, 'defs.v'), defs)!
	}
	os.write_file(os.join_path(valid, 'caller.v'), 'module sample
fn good() {
	inspect_slots([]Slot{})
	xs := relay([1, 8])
	inspect_slots(xs)
}
')!
	os.write_file(os.join_path(invalid, 'caller.v'), 'module sample
fn invalid() []Slot { return [1, 9] }
fn bad(n int) {
	inspect_slots([1, 9])
	mut xs := [1, 9]
	mut slots := []Slot{}
	slots = [1, 9]
	slots << xs
	consume(mut xs)
	mut inferred := [Slot(1)]
	inferred << n
}
fn plain(xs []int) {
	if xs.len > 0 { assert xs[0] >= 1 }
}
')!
	cmd := [@VEXE, '-no-prod-options', 'verify', '--solver', solver]
	valid_job := spawn os.exec([...cmd, valid])
	bad := os.exec([...cmd, invalid])
	good := valid_job.wait()
	assert good.exit_code == 0, good.output
	assert good.output.contains('proved return elements in []Slot range'), good.output
	assert good.output.contains('proved argument elements in []Slot range'), good.output
	assert good.output.contains('proved assertion'), good.output
	assert good.output.contains('proved match covers every reachable value'), good.output
	assert bad.exit_code == 1, bad.output
	for expected in ['argument element index = 1', 'return element index = 1',
		'argument elements in &[]Slot range', 'assigned element index = 1', 'appended element index = 1',
		'appended value in 1..8 range', 'can fail in `plain`'] {
		assert bad.output.contains(expected), bad.output
	}
}
