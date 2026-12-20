import os
import v.cmdexec

const tool_root = os.join_path(os.vtmp_dir(), 'vcheck_md_run_examples_${os.getpid()}')
const tool = os.join_path(tool_root, $if windows { 'vcheck-md.exe' } $else { 'vcheck-md' })

fn testsuite_begin() {
	os.rmdir_all(tool_root) or {}
	os.mkdir_all(tool_root) or { panic(err) }
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vcheck-md.v')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(tool_root) or {}
}

// check writes `markdown` to a file of its own, and runs `v check-md` on it.
fn check(name string, markdown string, flags []string, env map[string]string) os.Result {
	path := os.join_path(tool_root, '${name}.md')
	os.write_file(path, markdown) or { panic(err) }
	mut all_env := env.clone()
	all_env['VEXE'] = @VEXE
	// check-md launches v fmt for each formatted example. Skip optimizing the helper.
	flags_env := all_env['VFLAGS'] or { os.getenv('VFLAGS') }
	if '-no-prod-options' !in flags_env.fields() {
		all_env['VFLAGS'] = (flags_env + ' -no-prod-options').trim_space()
	}
	mut args := ['check-md', '-silent']
	args << flags
	args << path
	res, _ := cmdexec.run_merged_timed_with_env(tool, args, 300_000, all_env, true)
	return res
}

const failing_example = '```v\nx := [1, 2, 3]\nassert x.len == 4\n```\n'

fn test_an_example_whose_assert_holds_passes() {
	res := check('holds', '```v\nx := [1, 2, 3]\nassert x.len == 3\n```\n', [], {})
	assert res.exit_code == 0, res.output
}

fn test_an_example_whose_assert_fails_is_an_error() {
	res := check('fails', failing_example, [], {})
	assert res.exit_code != 0, res.output
	assert res.output.contains('failed when it was run'), res.output
	// the line of the fence, so the example can be found:
	assert res.output.contains('fails.md:1:1:'), res.output
	// and what the example itself said:
	assert res.output.contains('assert x.len == 4'), res.output
}

fn test_norun_keeps_a_failing_assert_compile_only() {
	res := check('norun', '```v norun\nx := [1, 2, 3]\nassert x.len == 4\n```\n', [], {})
	assert res.exit_code == 0, res.output
}

fn test_norun_can_be_combined_with_nofmt() {
	res := check('norun_nofmt', '```v nofmt norun\nx := [1, 2, 3]\nassert   x.len == 4\n```\n',
		[], {})
	assert res.exit_code == 0, res.output
}

fn test_the_compile_only_flag_runs_no_example() {
	res := check('compile_only', failing_example, ['-compile-only'], {})
	assert res.exit_code == 0, res.output
}

fn test_an_example_without_an_assert_is_not_run() {
	// If it were run, its exit code would fail the check.
	res := check('no_assert', '```v\nfn main() {\n\texit(3)\n}\n```\n', [], {})
	assert res.exit_code == 0, res.output
}

fn test_an_example_that_panics_before_its_assert_is_an_error() {
	res := check('panics', '```v\nx := []int{}\nprintln(x[5])\nassert x.len == 0\n```\n',
		[], {})
	assert res.exit_code != 0, res.output
	assert res.output.contains('failed when it was run'), res.output
}

fn test_an_example_that_never_ends_is_stopped_and_reported() {
	endless := '```v\nimport os\nimport time\n\nfor os.args.len > 0 {\n\ttime.sleep(50 * time.millisecond)\n}\nassert os.args.len == 0\n```\n'
	res := check('endless', endless, [], {
		'VCHECK_MD_RUN_TIMEOUT_MS': '1500'
	})
	assert res.exit_code != 0, res.output
	assert res.output.contains('did not finish within 1500 ms'), res.output
	assert res.output.contains('endless.md:1:1:'), res.output
}

fn test_a_timeout_that_is_not_a_positive_number_is_refused() {
	// Read as 0, each of these would let an example run forever.
	for value in ['0', '-5', 'abc', '60s', '1.5'] {
		res := check('bad_timeout', failing_example, [], {
			'VCHECK_MD_RUN_TIMEOUT_MS': value
		})
		assert res.exit_code != 0, '${value}: ${res.output}'
		assert res.output.contains('VCHECK_MD_RUN_TIMEOUT_MS must be'), '${value}: ${res.output}'
	}
}

fn test_an_example_runs_with_an_empty_stdin() {
	// An example that reads a line gets the end of the input at once, instead of waiting.
	res := check('stdin', "```v\nimport os\n\nline := os.get_raw_line()\nassert line == ''\n```\n",
		[], {})
	assert res.exit_code == 0, res.output
}

fn test_inline_assert_in_unformatted_example_runs() {
	res := check('inline_assert', '```v nofmt\nfn main() { assert false }\n```\n', [], {})
	assert res.exit_code != 0, res.output
	assert res.output.contains('failed when it was run'), res.output
}

fn test_assert_in_comments_and_strings_does_not_run_an_example() {
	res := check('text_only', "```v nofmt\n/*\nassert false\n*/\nprintln('text\nassert false\n')\nexit(3)\n```\n", [], {})
	assert res.exit_code == 0, res.output
}
