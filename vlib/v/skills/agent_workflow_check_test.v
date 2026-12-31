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
		'vlib/v/skills/v-lang/SKILL.md',
	]
	for rel in docs {
		text := os.read_file(os.join_path(root, rel))!
		assert text.contains('./vnew') || text.contains('vnew'), '${rel} must teach the vnew workflow'
		assert !text.contains('./v self'), '${rel} must not teach overwriting ./v'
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
}
