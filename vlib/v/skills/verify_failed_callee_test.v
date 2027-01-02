import os

const root = os.join_path(os.vtmp_dir(), 'v_skills_verify_callee_${os.getpid()}')

// v-verify/references/CONTRACTS.md describes which failed callees block their callers.
fn test_only_a_failed_contract_blocks_callers() {
	solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) or {
		eprintln('Skipping: install z3')
		return
	}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'callees.v')
	os.write_file(path, 'module callees
fn plain(x int) int { return 7 / x }
fn promised(x int) int ensures result > x { return x }
pub fn free(x int) { plain(x) assert x == x }
pub fn blocked(x int) { promised(x) assert x == x }
')!
	result := os.exec([@VEXE, '-no-prod-options', 'verify', '--solver', solver, path])
	assert result.exit_code == 1, result.output
	assert !result.output.contains('not proved in `free`'), result.output
	assert result.output.contains('not proved in `blocked`'), result.output
}
