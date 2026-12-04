module main

import os

fn test_vls_env_passes_workspace_compiler() {
	ws := Workspace{
		compiler: '/tmp/fake-v'
		root:     os.real_path(os.vtmp_dir())
	}
	// No explicit override: the workspace compiler is passed through so a
	// checkout launch without a global `v` still analyzes correctly.
	old := os.getenv('VLS_V_COMMAND')
	os.unsetenv('VLS_V_COMMAND')
	env := vls_env(ws)
	assert env['VLS_V_COMMAND'] == '/tmp/fake-v', env['VLS_V_COMMAND']
	if old != '' {
		os.setenv('VLS_V_COMMAND', old, true)
	} else {
		os.unsetenv('VLS_V_COMMAND')
	}
}

fn test_vls_env_respects_an_explicit_override() {
	ws := Workspace{
		compiler: '/tmp/fake-v'
		root:     os.real_path(os.vtmp_dir())
	}
	old := os.getenv('VLS_V_COMMAND')
	os.setenv('VLS_V_COMMAND', '/tmp/custom-v', true)
	env := vls_env(ws)
	assert env['VLS_V_COMMAND'] == '/tmp/custom-v', env['VLS_V_COMMAND']
	if old != '' {
		os.setenv('VLS_V_COMMAND', old, true)
	} else {
		os.unsetenv('VLS_V_COMMAND')
	}
}

fn test_vls_rename_is_a_read_only_plan() {
	spec := spec_vls_rename()
	assert spec.read_only(), 'v_vls_rename must be read-only: it returns a plan without modifying files'
	assert spec.tool.name == 'v_vls_rename'
	desc := spec.tool.description.to_lower()
	assert desc.contains('plan'), spec.tool.description
	assert desc.contains('read-only') || desc.contains('no file'), spec.tool.description
}
