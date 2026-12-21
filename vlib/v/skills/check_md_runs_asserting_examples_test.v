import os
import v.cmdexec

// The v-tools skill says that `v check-md` runs an example that contains an `assert`,
// and that `v norun` keeps such an example compile-only.
fn check_md(name string, markdown string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'skills_check_md_runs_${os.getpid()}_${name}')
	os.mkdir_all(root) or { panic(err) }
	path := os.join_path(root, '${name}.md')
	os.write_file(path, markdown) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	res, _ := cmdexec.run_merged_timed_with_env(@VEXE, ['check-md', '-silent', path], 180_000, {
		'VFLAGS': (os.getenv('VFLAGS') + ' -no-prod-options').trim_space()
	}, true)
	return res
}

fn test_check_md_runs_an_example_that_asserts() {
	holds_job := spawn check_md('holds', '```v\nassert [1, 2, 3].len == 3\n```\n')
	fails := check_md('fails', '```v\nassert [1, 2, 3].len == 4\n```\n')
	holds := holds_job.wait()
	assert holds.exit_code == 0, holds.output
	assert fails.exit_code != 0, fails.output
	assert fails.output.contains('failed when it was run'), fails.output
}

fn test_check_md_does_not_run_a_norun_example() {
	res := check_md('norun', '```v norun\nassert [1, 2, 3].len == 4\n```\n')
	assert res.exit_code == 0, res.output
}
