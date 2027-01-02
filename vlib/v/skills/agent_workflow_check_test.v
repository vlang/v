module main

import os

// The agent-facing skills and MCP instructions must agree with the vnew build
// workflow and the recent selective test options.
fn test_agent_workflow_skills_match_current_compiler() {
	root := @VEXEROOT
	docs := [
		'vlib/v/skills/v-workflow/SKILL.md',
		'vlib/v/skills/v-workflow/references/COMPILER-WORKFLOW.md',
		'vlib/v/skills/v-workflow/references/V-MOD.md',
		'vlib/v/skills/v-mcp/SKILL.md',
		'vlib/v/skills/v-mcp/references/TOOLS.md',
		'vlib/v/skills/v-lang/SKILL.md',
		'vlib/v/skills/v-testing/SKILL.md',
		'vlib/v/skills/v-testing/references/PATTERNS.md',
	]
	for rel in docs {
		text := os.read_file(os.join_path(root, rel))!
		assert !text.contains('./v self'), '${rel} must not teach overwriting ./v'
		for stale in ['./v -check', './v -silent', './v fmt', './v test'] {
			assert !text.contains(stale), '${rel} still teaches `${stale}`'
		}
	}
	for rel in [
		'vlib/v/skills/v-workflow/SKILL.md',
		'vlib/v/skills/v-workflow/references/COMPILER-WORKFLOW.md',
		'vlib/v/skills/v-workflow/references/V-MOD.md',
	] {
		text := os.read_file(os.join_path(root, rel))!
		assert text.contains('./v -g -keepc -o ./vnew cmd/v'), '${rel} must teach the vnew build'
	}
	workflow := os.read_file(os.join_path(root, 'vlib/v/skills/v-workflow/SKILL.md'))!
	assert workflow.contains('-g -keepc -o ./vnew cmd/v'), workflow
	assert workflow.contains('--changed --cache'), workflow
	assert workflow.contains('--cache-refresh'), workflow
	testing := os.read_file(os.join_path(root, 'vlib/v/skills/v-testing/SKILL.md'))!
	for flag in ['--changed', '--cache', '--cache-refresh', '-seed', 'VTEST_CACHE_SALT'] {
		assert testing.contains(flag), 'v-testing skill omits ${flag}'
	}
	assert !testing.contains('environment switches'), 'only the listed variables are in the verdict key'
	mcp_tools := os.read_file(os.join_path(root, 'vlib/v/skills/v-mcp/references/TOOLS.md'))!
	for arg in ['"cache": true', '"cache_refresh": true', '"cache_dir"', '"salt"', '"seed"',
		'`passed_from_cache`', 'refused with `--read-only`'] {
		assert mcp_tools.contains(arg), 'v-mcp TOOLS.md omits ${arg}'
	}
}

// Exercise the --cache and --cache-refresh options documented by the skills.
fn test_agent_test_cache_and_refresh() {
	// Nested test runs must not inherit a selection filter from the outer
	// invocation, e.g. VTEST_ONLY or v_test_run's `only` argument, nor the
	// VTEST_RESUME_DIR of `ci/common/runner.v`, which turns the cache off.
	outer_settings := ['VTEST_ONLY', 'VTEST_ONLY_FN', 'VTEST_RESUME_DIR', 'VTEST_CACHE_SALT',
		'VTEST_HIDE_OK']
	mut saved := map[string]string{}
	for name in outer_settings {
		if value := os.getenv_opt(name) {
			saved[name] = value
		}
		os.unsetenv(name)
	}
	defer {
		for name in outer_settings {
			if name in saved {
				os.setenv(name, saved[name], true)
			} else {
				os.unsetenv(name)
			}
		}
	}
	root := os.join_path(os.vtmp_dir(), 'skill_test_cache_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'cached_test.v')
	os.write_file(src, 'module cached\n\nfn test_cached() {\n\tassert true\n}\n')!
	cache := os.join_path(root, 'verdicts')
	first := os.exec([@VEXE, '-silent', 'test', '--cache=${cache}', src])
	assert first.exit_code == 0, first.output
	second := os.exec([@VEXE, '-silent', 'test', '--cache=${cache}', src])
	assert second.exit_code == 0, second.output
	assert second.output.contains('passed from cache'), second.output
	refresh := os.exec([@VEXE, '-silent', 'test', '--cache=${cache}', '--cache-refresh', src])
	assert refresh.exit_code == 0, refresh.output
	assert !refresh.output.contains('passed from cache'), refresh.output
	reused := os.exec([@VEXE, '-silent', 'test', '--cache=${cache}', src])
	assert reused.exit_code == 0, reused.output
	assert reused.output.contains('passed from cache'), reused.output
	// The key knows the V sources only: the pass survives a change to a data file
	// the test reads, until VTEST_CACHE_SALT changes with it. Variables that are
	// not in the key, such as VTEST_HIDE_OK, do not matter.
	data := os.join_path(root, 'data.txt')
	os.write_file(data, 'good')!
	reader := os.join_path(root, 'reader_test.v')
	os.write_file(reader,
		"module reader\n\nimport os\n\nfn test_data() {\n\tassert os.read_file(os.join_path(os.dir(@FILE), 'data.txt'))! == 'good'\n}\n")!
	read_good := os.exec([@VEXE, '-silent', 'test', '--cache=${cache}', reader])
	assert read_good.exit_code == 0, read_good.output
	assert !read_good.output.contains('passed from cache'), read_good.output
	os.write_file(data, 'bad')!
	os.setenv('VTEST_HIDE_OK', '1', true)
	stale := os.exec([@VEXE, '-silent', 'test', '--cache=${cache}', reader])
	assert stale.exit_code == 0, stale.output
	assert stale.output.contains('passed from cache'), stale.output
	os.setenv('VTEST_CACHE_SALT', 'bad data', true)
	salted := os.exec([@VEXE, '-silent', 'test', '--cache=${cache}', reader])
	os.unsetenv('VTEST_CACHE_SALT')
	assert salted.exit_code == 1, salted.output
	// A fixed -seed must reach the test process through VTEST_SEED.
	seeded_src := os.join_path(root, 'seeded_test.v')
	os.write_file(seeded_src,
		"module seeded\n\nimport os\n\nfn test_seed_reaches_process() {\n\tassert os.getenv('VTEST_SEED') == '42'\n}\n")!
	seeded := os.exec([@VEXE, '-silent', 'test', '-seed', '42', seeded_src])
	assert seeded.exit_code == 0, seeded.output
}
