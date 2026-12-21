module main

import arrays
import os

fn test_module_profiles() ! {
	root := os.join_path(os.vtmp_dir(), 'profiles_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	rejected_path := os.join_path(root, 'rejected.v')
	os.write_file(rejected_path, "@[profile: 'ravenscar']
module main
fn worker(mut a []int) { a[0]++ }
fn main() {
 mut a := [1]
 t := spawn worker(mut a)
 t.wait()
}")!
	os.write_file(path, "@[profile: 'ravenscar']
module main
fn worker(a chan int) { a <- 2 }
fn main() {
 a := chan int{cap:1}
 t := spawn worker(a)
 t.wait()
 n := <-a
 assert n == 2
}")!
	rejected_job := spawn os.exec([@VEXE, '-check', rejected_path])
	valid := os.exec([@VEXE, 'run', path])
	rejected := rejected_job.wait()
	assert rejected.exit_code != 0 && rejected.output.contains('ravenscar workers'), rejected.output
	assert valid.exit_code == 0, valid.output
	indirect_path := os.join_path(root, 'indirect.v')
	os.write_file(indirect_path, "@[profile: 'ravenscar']
module main
fn worker(n int) { println(n) }
fn main() {
 task := worker
 t := spawn task(1)
 t.wait()
}")!
	os.write_file(path, "@[profile: 'ravenscar']
module main
fn worker(c chan []int) { c <- [3] }
fn main(){ c := chan []int{cap:1} t := spawn worker(c) t.wait() }
")!
	indirect_job := spawn os.exec([@VEXE, '-check', indirect_path])
	channel := os.exec([@VEXE, '-check', path])
	indirect := indirect_job.wait()
	assert indirect.exit_code != 0 && indirect.output.contains('direct worker'), indirect.output
	assert channel.exit_code != 0 && channel.output.contains('channel payloads'), channel.output
	solver := os.find_abs_path_of_executable('z3') or { return }
	os.write_file(path, "@[verify: 'silver']
module sample
fn checked(n int) { assert n == n }
fn unsupported() { for {} }")!
	proof := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, '--allow-skips',
		path])
	assert proof.exit_code == 3 && proof.output.contains('1 skipped'), proof.output
}

fn test_module_proof_levels() ! {
	solver := os.find_abs_path_of_executable('z3') or { return }
	root := os.join_path(os.vtmp_dir(), 'levels_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut expected := map[string]int{}
	for level, code in {
		'stone':  0
		'bronze': 3
		'silver': 3
	} {
		path := os.join_path(root, '${level}.v')
		os.write_file(path, "@[verify: '${level}']
module sample
fn checked(n int) { assert n == n }
pub fn unsupported() { for {} }")!
		expected[path] = code
	}
	for level, visibility in {
		'gold':     'pub '
		'platinum': ''
	} {
		for clause in ['', ' ensures result == n'] {
			variant := if clause == '' { 'plain' } else { 'ensures' }
			path := os.join_path(root, '${level}_${variant}.v')
			os.write_file(path, "@[verify: '${level}']
module sample
fn checked(n int) { assert n == n }
${visibility}fn identity(n int) int${clause} { return n }")!
			expected[path] = if clause == '' { 3 } else { 0 }
		}
	}
	// Bound the number of simultaneous verifier and solver processes.
	for paths in arrays.chunk(expected.keys(), 3) {
		mut workers := []thread os.Result{}
		for path in paths {
			workers << spawn os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver,
				'--allow-skips', path])
		}
		for i, proof in workers.wait() {
			path := paths[i]
			assert proof.exit_code == expected[path], '${path}: ${proof.output}'
		}
	}
}

fn test_ravenscar_worker_results_and_project_modules() ! {
	root := os.join_path(os.vtmp_dir(), 'worker_profile_${os.getpid()}')
	lib := os.join_path(root, 'storage')
	os.mkdir_all(lib)!
	defer { os.rmdir_all(root) or {} }
	entry := os.join_path(root, 'main.v')
	profile := "@[profile: 'ravenscar']\nmodule main\n"
	mut cases := map[string]string{}
	for source, expected in {
		'fn worker() []int { return [1] }':               'ravenscar worker results'
		'fn worker() chan []int { return chan []int{} }': 'result channel payloads'
		'fn worker() int { unsafe { return 1 } }':        'ravenscar prohibits unsafe'
	} {
		dir := os.join_path(root, 'case_${cases.len}')
		os.mkdir_all(dir)!
		cases[dir] = expected
		os.write_file(os.join_path(dir, 'main.v'), profile + source + '\nfn main() { t := spawn worker() println(t.wait()) }')!
	}
	mut workers := []thread os.Result{}
	for dir, _ in cases {
		workers << spawn os.exec([@VEXE, '-check', dir])
	}
	messages := cases.values()
	for i, bad in workers.wait() {
		expected := messages[i]
		assert bad.exit_code != 0 && bad.output.contains(expected), bad.output
	}
	source := 'import storage as s
fn worker() int { return s.read() }
fn main() { t := spawn worker() assert t.wait() == 1 }
'
	file := os.join_path(lib, 'storage.v')
	os.write_file(file, '@[has_globals]\nmodule storage\n__global total int\npub fn read() int { return total }')!
	os.write_file(entry, profile + source)!
	check_job := spawn os.exec([@VEXE, '-check', root])
	serial := os.exec([@VEXE, '-no-parallel', '-check', root])
	for bad in [check_job.wait(), serial] {
		assert bad.exit_code != 0 && bad.output.contains('ravenscar prohibits mutable globals'), bad.output
	}
	os.write_file(entry, 'module main\n' + source)!
	normal := os.exec([@VEXE, '-check', root])
	assert normal.exit_code == 0, normal.output
	os.write_file(file, 'module storage\npub fn read() int { return 1 }')!
	os.write_file(entry, profile + source)!
	ok := os.exec([@VEXE, 'run', root])
	assert ok.exit_code == 0, ok.output
}
