module compute

import os

fn validate_fixture() ProgramMetadata {
	return ProgramMetadata{
		schema_version: metadata_schema_version
		source:         SourceInfo{
			language: 'wgsl'
			compiler: 'naga'
		}
		targets:        [
			TargetInfo{
				format:        'spirv'
				artifact_path: 'add.spv'
			},
		]
		entry_points:   [
			EntryPointInfo{
				name:      'main'
				stage:     'compute'
				resources: [
					ResourceInfo{
						name:         'input'
						group_or_set: 0
						binding:      0
					},
				]
			},
		]
	}
}

fn assert_metadata_rejected(metadata ProgramMetadata, want string) {
	if _ := metadata.validate() {
		assert false, 'expected validate to reject with "${want}"'
	} else {
		assert err.msg().contains(want), 'expected "${want}" in "${err.msg()}"'
	}
}

fn test_validate_accepts_valid_metadata() ! {
	validate_fixture().validate()!
}

fn test_validate_rejects_bad_schema_version() {
	mut metadata := validate_fixture()
	metadata.schema_version = metadata_schema_version + 1
	assert_metadata_rejected(metadata, 'unsupported compute metadata schema version')
}

fn test_validate_rejects_empty_language() {
	mut metadata := validate_fixture()
	metadata.source.language = ''
	assert_metadata_rejected(metadata, 'source.language is empty')
}

fn test_validate_rejects_empty_compiler() {
	mut metadata := validate_fixture()
	metadata.source.compiler = ''
	assert_metadata_rejected(metadata, 'source.compiler is empty')
}

fn test_validate_rejects_no_targets() {
	mut metadata := validate_fixture()
	metadata.targets = []TargetInfo{}
	assert_metadata_rejected(metadata, 'no targets')
}

fn test_validate_rejects_empty_target_format() {
	mut metadata := validate_fixture()
	metadata.targets[0].format = ''
	assert_metadata_rejected(metadata, 'target format is empty')
}

fn test_validate_rejects_empty_artifact_path() {
	mut metadata := validate_fixture()
	metadata.targets[0].artifact_path = ''
	assert_metadata_rejected(metadata, 'has no artifact path')
}

fn test_validate_rejects_absolute_artifact_path() {
	mut metadata := validate_fixture()
	metadata.targets[0].artifact_path = os.join_path(os.temp_dir(), 'add.spv')
	assert_metadata_rejected(metadata, 'artifact path must be relative')
}

fn test_validate_rejects_parent_dir_artifact_path() {
	mut metadata := validate_fixture()
	metadata.targets[0].artifact_path = '../escape.spv'
	assert_metadata_rejected(metadata, 'must not contain ..')
}

fn test_validate_rejects_duplicate_target_format() {
	mut metadata := validate_fixture()
	metadata.targets << TargetInfo{
		format:        'spirv'
		artifact_path: 'other.spv'
	}
	assert_metadata_rejected(metadata, 'duplicate target format spirv')
}

fn test_validate_rejects_no_entry_points() {
	mut metadata := validate_fixture()
	metadata.entry_points = []EntryPointInfo{}
	assert_metadata_rejected(metadata, 'no entry points')
}

fn test_validate_rejects_empty_entry_point_name() {
	mut metadata := validate_fixture()
	metadata.entry_points[0].name = ''
	assert_metadata_rejected(metadata, 'entry point name is empty')
}

fn test_validate_rejects_duplicate_entry_point() {
	mut metadata := validate_fixture()
	metadata.entry_points << EntryPointInfo{
		name:  'main'
		stage: 'fragment'
	}
	assert_metadata_rejected(metadata, 'duplicate entry point main')
}

fn test_validate_rejects_missing_stage() {
	mut metadata := validate_fixture()
	metadata.entry_points[0].stage = ''
	assert_metadata_rejected(metadata, 'has no stage')
}

fn test_validate_rejects_unnamed_resource() {
	mut metadata := validate_fixture()
	metadata.entry_points[0].resources[0].name = ''
	assert_metadata_rejected(metadata, 'has an unnamed resource')
}

fn test_validate_rejects_duplicate_resource_name() {
	mut metadata := validate_fixture()
	metadata.entry_points[0].resources << ResourceInfo{
		name:         'input'
		group_or_set: 1
		binding:      1
	}
	assert_metadata_rejected(metadata, 'duplicate resource input')
}

fn test_validate_rejects_duplicate_binding() {
	mut metadata := validate_fixture()
	metadata.entry_points[0].resources << ResourceInfo{
		name:         'other'
		group_or_set: 0
		binding:      0
	}
	assert_metadata_rejected(metadata, 'duplicate binding 0:0')
}

fn test_validate_accepts_valid_manifest() ! {
	manifest := Manifest{
		version:  manifest_version
		programs: [
			ProgramSpec{
				name:    'add'
				source:  'add.slang'
				entries: ['main']
				targets: ['spirv']
			},
			ProgramSpec{
				name:    'mul'
				source:  'mul.wgsl'
				entries: ['main', 'helper']
				targets: ['wgsl']
			},
		]
	}
	manifest.validate()!
}

fn test_validate_accepts_in_memory_target_bytes() ! {
	mut metadata := validate_fixture()
	metadata.targets[0].artifact_path = ''
	metadata.targets[0].artifact_bytes = [u8(0x03), 0x02, 0x23, 0x07]
	metadata.validate()!
}
