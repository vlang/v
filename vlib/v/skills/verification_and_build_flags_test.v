module main

import arrays.parallel
import os

// Exercise the partial-coverage and solver options documented in v-verify.
fn test_verification_skill_exits_and_coverage() {
	root := os.join_path(os.vtmp_dir(), 'skill_verify_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'sample.v')
	os.write_file(src, 'module sample\nfn unsupported() { again: unsafe { goto again } }\n')!
	empty := os.exec([@VEXE, '-no-prod-options', 'verify', '--allow-skips', root])
	assert empty.exit_code == 3, empty.output
	assert empty.output.contains('0 functions checked from the selection; 1 skipped'), empty.output
	os.write_file(src, 'module sample\nfn successor(x u32) u32\n\trequires x < 100\n\tensures result == x + 1\n{\n\treturn x + 1\n}\n')!
	invalid := os.exec([@VEXE, '-no-prod-options', 'verify', '--timeout-ms', '0', src])
	assert invalid.exit_code == 2, invalid.output
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	queries := os.join_path(root, 'out.smt2')
	broken := os.join_path(root, 'broken.v')
	os.write_file(broken, 'module sample\nfn broken(x int) { assert x > 0 }\n')!
	failed_job := spawn os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, broken])
	proof := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver-kind', 'z3', '--solver', solver,
		'--resource-limit', '2000000', '--emit-smt', queries, src])
	failed := failed_job.wait()
	assert proof.exit_code == 0, proof.output
	assert proof.output.contains('1 functions checked; 0 skipped'), proof.output
	assert os.file_size(queries) > 0
	assert failed.exit_code == 1, failed.output
	assert failed.output.contains('1 disproved'), failed.output
}

// The optimization level and the build mode of V itself are independent.
fn test_workflow_skill_optimization_and_manifest() {
	root := os.join_path(os.vtmp_dir(), 'skill_optimization_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, "fn main() { \$if prod { \$compile_error('unexpected production mode') } }\n")!
	levels := ['-O0', '-O1', '-O2', '-O3', '-Os', '-Oz']
	results := parallel.amap(levels, fn [src] (level string) os.Result {
		return os.exec([@VEXE, level, '-check', src])
	}, workers: 3)
	for i, result in results {
		assert result.exit_code == 0, '${levels[i]}: ${result.output}'
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sample' require_vprod: true }\n")!
	checked := os.exec([@VEXE, '-check', src])
	if checked.exit_code != 0 {
		assert checked.output.contains('require_vprod requires a V compiler built with -prod'), checked.output
	}
}

// The parser rejects method contracts before the formatter can process them.
// Compile the exact negative example from the skill instead.
fn test_verification_skill_rejected_method_contract() {
	doc := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'v', 'skills', 'v-verify', 'references',
		'CONTRACTS.md'))!
	src := doc.all_after('## Rejected forms').all_after('```v ignore\n').all_before('```')
	assert src.contains('fn (mut c Counter) bump()')
	path := os.join_path(os.vtmp_dir(), 'skill_method_contract_${os.getpid()}.v')
	os.write_file(path, src)!
	defer { os.rm(path) or {} }
	checked := os.exec([@VEXE, '-check', path])
	assert checked.exit_code != 0
	assert checked.output.contains('function contracts are unsupported on methods'), checked.output
}

// Keep the two modules independent so both proofs can run against stable inputs.
fn verify_range_variants(root string, solver string, file string, invalid_source string) !(os.Result, os.Result) {
	invalid := root + '_invalid'
	os.mkdir(invalid)!
	defer { os.rmdir_all(invalid) or {} }
	os.cp_all(root, invalid, false)!
	os.write_file(os.join_path(invalid, file), invalid_source)!
	command := [@VEXE, '-no-prod-options', 'verify', '--solver', solver]
	valid_job := spawn os.exec([...command, root])
	failed := os.exec([...command, invalid])
	return valid_job.wait(), failed
}

fn test_verification_skill_module_ranges() ! {
	root := os.join_path(os.vtmp_dir(), 'skill_ranges_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'ranges.v')
	source := 'module sample
fn bounded(p Percent) { assert p >= 0 && p <= 100 }
fn narrow(n int) Percent
	requires n >= 0 && n <= 100
{
	return Percent(n)
}'
	os.write_file(src, source)!
	os.write_file(os.join_path(root, 'types.v'), 'module sample\ntype Percent = int in 0..100\n')!
	checked := os.exec([@VEXE, '-shared', '-check', root])
	assert checked.exit_code == 0, checked.output
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	proof, failed := verify_range_variants(root, solver, 'ranges.v', source.replace('requires n >= 0 && n <= 100', ''))!
	assert proof.exit_code == 0, proof.output
	assert proof.output.contains('proved assertion'), proof.output
	assert proof.output.contains('proved value in Percent range'), proof.output
	assert failed.exit_code == 1 && failed.output.contains('value in Percent range'), failed.output
}

fn check_imported_range_and_named_arguments() ! {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'range_import_${os.getpid()}')
	module_dir := os.join_path(root, 'units')
	os.mkdir_all(module_dir)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(module_dir, 'units.v'), 'module units
pub type Percent = int in 0..100
pub fn value(x int, p Percent) int ensures result == int(p) { return int(p) }
')!
	source := 'module main
import units as u
fn bounded(p u.Percent) { assert p <= u.Percent.max }
fn main(){ assert units_value(50) == 50 }
fn units_value(n int) int requires n >= 0 && n <= 100 ensures result == n {
 return u.value(p:u.Percent(n),x:1)
}
'
	path := os.join_path(root, 'check.v')
	os.write_file(path, source)!
	ok, bad := verify_range_variants(root, solver, 'check.v', source.replace('n <= 100', 'n <= 101'))!
	assert ok.exit_code == 0 && ok.output.contains('proved argument in Percent range'), ok.output
	assert bad.exit_code == 1 && bad.output.contains('value in u.Percent range'), bad.output
}

fn check_imported_range_indexed_write() ! {
	root := os.join_path(os.vtmp_dir(), 'indexed_range_${os.getpid()}')
	lib := os.join_path(root, 'units')
	os.mkdir_all(lib)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(lib, 'units.v'), 'module units\npub type Slot = int in 1..8')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
import units as u
fn main() {
 mut slots := []u.Slot{len: 1, init: 1}
 slots[0] = 9
}')!
	bad := os.exec([@VEXE, '-check', root])
	assert bad.exit_code != 0 && bad.output.contains('outside u.Slot range'), bad.output
}

fn test_imported_range_checks() ! {
	root := os.join_path(os.vtmp_dir(), 'range_batch_import_${os.getpid()}')
	lib := os.join_path(root, 'units')
	os.mkdir_all(lib)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(lib, 'units.v'), 'module units\npub type Slot = int in 1..8')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
import units as u
fn main() {
 mut slots := []u.Slot{}
 values := [1, 9]
 slots << values
}')!
	// The runtime build can overlap the indexed write check and both solver runs.
	batch_job := spawn os.exec([@VEXE, 'run', root])
	defer {
		bad := batch_job.wait()
		assert bad.exit_code != 0 && bad.output.contains('outside integer range 1..8'), bad.output
	}
	check_imported_range_indexed_write()!
	check_imported_range_and_named_arguments()!
}
