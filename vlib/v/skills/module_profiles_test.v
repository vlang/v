module main

import os

fn test_module_profiles() ! {
	root := os.join_path(os.vtmp_dir(), 'profiles_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, "@[profile: 'ravenscar']
module main
fn worker(mut a []int) { a[0]++ }
fn main() {
 mut a := [1]
 t := spawn worker(mut a)
 t.wait()
}")!
	rejected := os.exec([@VEXE, '-check', path])
	assert rejected.exit_code != 0 && rejected.output.contains('ravenscar workers'), rejected.output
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
	valid := os.exec([@VEXE, 'run', path])
	assert valid.exit_code == 0, valid.output
	os.write_file(path, "@[profile: 'ravenscar']
module main
fn worker(n int) { println(n) }
fn main() {
 task := worker
 t := spawn task(1)
 t.wait()
}")!
	indirect := os.exec([@VEXE, '-check', path])
	assert indirect.exit_code != 0 && indirect.output.contains('direct worker'), indirect.output
	os.write_file(path, "@[profile: 'ravenscar']
module main
fn worker(c chan []int) { c <- [3] }
fn main(){ c := chan []int{cap:1} t := spawn worker(c) t.wait() }
")!
	channel := os.exec([@VEXE, '-check', path])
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
	path := os.join_path(root, 'sample.v')
	for level, code in {
		'stone':  0
		'bronze': 3
		'silver': 3
	} {
		os.write_file(path, "@[verify: '${level}']
module sample
fn checked(n int) { assert n == n }
pub fn unsupported() { for {} }")!
		proof := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, '--allow-skips',
			path])
		assert proof.exit_code == code, proof.output
	}
	for level, visibility in {
		'gold':     'pub '
		'platinum': ''
	} {
		for clause in ['', ' ensures result == n'] {
			os.write_file(path, "@[verify: '${level}']
module sample
fn checked(n int) { assert n == n }
${visibility}fn identity(n int) int${clause} { return n }")!
			proof := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, '--allow-skips',
				path])
			expected := if clause == '' { 3 } else { 0 }
			assert proof.exit_code == expected, proof.output
		}
	}
}
