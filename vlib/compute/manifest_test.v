module compute

import os

fn program_toml(name string, source string, entries string, targets string) string {
	return '
[[program]]
name = "${name}"
source = "${source}"
entries = ${entries}
targets = ${targets}
'
}

fn manifest_toml(version int, programs string) string {
	return 'version = ${version}
${programs}'
}

fn add_program_toml() string {
	return program_toml('add', 'shaders/add.slang', '["main"]', '["spirv", "wgsl"]')
}

fn assert_manifest_rejected(text string, want string) {
	if _ := decode_manifest(text) {
		assert false, 'expected an error containing "${want}"'
	} else {
		assert err.msg().contains(want), 'expected "${want}" in "${err.msg()}"'
	}
}

fn test_decode_manifest_reads_program_tables() ! {
	text := manifest_toml(manifest_version, add_program_toml() +
		program_toml('mul', 'shaders/mul.wgsl', '["main", "helper"]', '["wgsl"]'))
	manifest := decode_manifest(text)!
	assert manifest.version == manifest_version
	assert manifest.programs.len == 2
	assert manifest.programs[0].name == 'add'
	assert manifest.programs[0].source == 'shaders/add.slang'
	assert manifest.programs[0].entries == ['main']
	assert manifest.programs[0].targets == ['spirv', 'wgsl']
	assert manifest.programs[1].name == 'mul'
	assert manifest.programs[1].entries == ['main', 'helper']
	assert manifest.programs[1].targets == ['wgsl']
}

fn test_manifest_program_named() ! {
	manifest := decode_manifest(manifest_toml(manifest_version, add_program_toml()))!
	if add := manifest.program_named('add') {
		assert add.source == 'shaders/add.slang'
		assert add.entries == ['main']
	} else {
		assert false, 'program add not found'
	}
	assert manifest.program_named('mul') == none
}

fn test_manifest_rejects_wrong_version() {
	assert_manifest_rejected(manifest_toml(manifest_version + 1, add_program_toml()),
		'unsupported .vcompute manifest version')
}

fn test_manifest_rejects_no_programs() {
	assert_manifest_rejected(manifest_toml(manifest_version, ''), 'declares no programs')
}

fn test_manifest_rejects_program_without_name() {
	text := manifest_toml(manifest_version, program_toml('', 'shaders/add.slang',
		'["main"]', '["spirv"]'))
	assert_manifest_rejected(text, 'program without a name')
}

fn test_manifest_rejects_duplicate_program_names() {
	text := manifest_toml(manifest_version, add_program_toml() + add_program_toml())
	assert_manifest_rejected(text, 'duplicate program add')
}

fn test_manifest_rejects_program_name_with_path_separator() {
	text := manifest_toml(manifest_version, program_toml('../escape', 'shaders/add.slang',
		'["main"]', '["spirv"]'))
	assert_manifest_rejected(text, 'plain file name')
}

fn test_manifest_rejects_absolute_source() {
	source := os.join_path(os.temp_dir(), 'add.slang').replace('\\', '/')
	text := manifest_toml(manifest_version, program_toml('add', source, '["main"]',
		'["spirv"]'))
	assert_manifest_rejected(text, 'source must be relative')
}

fn test_manifest_rejects_program_without_source() {
	text := manifest_toml(manifest_version, program_toml('add', '', '["main"]', '["spirv"]'))
	assert_manifest_rejected(text, 'has no source')
}

fn test_manifest_rejects_unsupported_source_extension() {
	text := manifest_toml(manifest_version, program_toml('add', 'shaders/add.hlsl',
		'["main"]', '["spirv"]'))
	assert_manifest_rejected(text, 'unsupported source shaders/add.hlsl')
}

fn test_manifest_rejects_empty_entries() {
	text := manifest_toml(manifest_version, program_toml('add', 'shaders/add.slang', '[]',
		'["spirv"]'))
	assert_manifest_rejected(text, 'declares no entry points')
}

fn test_manifest_rejects_empty_targets() {
	text := manifest_toml(manifest_version, program_toml('add', 'shaders/add.slang',
		'["main"]', '[]'))
	assert_manifest_rejected(text, 'declares no targets')
}
