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
	mcp_tools := os.read_file(os.join_path(root, 'vlib/v/skills/v-mcp/references/TOOLS.md'))!
	for arg in ['"cache": true', '"cache_refresh": true', '"seed"'] {
		assert mcp_tools.contains(arg), 'v-mcp TOOLS.md omits ${arg}'
	}
}

// Exercise the --cache and --cache-refresh options documented by the skills.
fn test_agent_test_cache_and_refresh() {
	// Nested test runs must not inherit a selection filter from the outer
	// invocation, e.g. VTEST_ONLY or v_test_run's `only` argument.
	saved_only := os.getenv_opt('VTEST_ONLY')
	saved_only_fn := os.getenv_opt('VTEST_ONLY_FN')
	os.unsetenv('VTEST_ONLY')
	os.unsetenv('VTEST_ONLY_FN')
	defer {
		if val := saved_only {
			os.setenv('VTEST_ONLY', val, true)
		} else {
			os.unsetenv('VTEST_ONLY')
		}
		if val := saved_only_fn {
			os.setenv('VTEST_ONLY_FN', val, true)
		} else {
			os.unsetenv('VTEST_ONLY_FN')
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
	// A fixed -seed must reach the test process through VTEST_SEED.
	seeded_src := os.join_path(root, 'seeded_test.v')
	os.write_file(seeded_src,
		"module seeded\n\nimport os\n\nfn test_seed_reaches_process() {\n\tassert os.getenv('VTEST_SEED') == '42'\n}\n")!
	seeded := os.exec([@VEXE, '-silent', 'test', '-seed', '42', seeded_src])
	assert seeded.exit_code == 0, seeded.output
}
