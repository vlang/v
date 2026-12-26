module compute

fn metadata_fixture() ProgramMetadata {
	return ProgramMetadata{
		schema_version: metadata_schema_version
		source:         SourceInfo{
			language:         'slang'
			compiler:         'slangc'
			compiler_version: '2025.1.2'
			source_hash:      'source-hash'
		}
		targets:        [
			TargetInfo{
				format:        'spirv'
				profile:       'vulkan1.3'
				artifact_path: 'shaders/add.spv'
				artifact_hash: 'a'.repeat(64)
			},
			TargetInfo{
				format:        'wgsl'
				artifact_path: 'shaders/add.wgsl'
				artifact_hash: 'b'.repeat(64)
			},
		]
		entry_points:   [
			EntryPointInfo{
				name:                  'main'
				stage:                 'compute'
				workgroup_size:        [u32(8), 8, 1]
				resources:             [
					ResourceInfo{
						name:         'input'
						kind:         'storage_buffer'
						access:       'read'
						group_or_set: 0
						binding:      0
						element_type: 'f32'
						array_shape:  '[]'
						minimum_size: 1024
						layout:       'std430'
					},
					ResourceInfo{
						name:         'output'
						kind:         'storage_buffer'
						access:       'write'
						group_or_set: 0
						binding:      1
						element_type: 'f32'
						array_shape:  '[4]'
						minimum_size: 4096
						layout:       'std430'
					},
				]
				required_capabilities: ['shaderInt64']
			},
			EntryPointInfo{
				name:           'reduction'
				stage:          'compute'
				workgroup_size: [u32(64), 1, 1]
			},
		]
	}
}

fn test_metadata_json_round_trip() ! {
	original := metadata_fixture()
	for encoded in [original.encode(), original.encode_pretty()] {
		decoded := decode_metadata(encoded)!
		assert decoded == original
	}
}

fn test_metadata_target_accessor() {
	metadata := metadata_fixture()
	if spirv := metadata.target('spirv') {
		assert spirv.profile == 'vulkan1.3'
		assert spirv.artifact_path == 'shaders/add.spv'
		assert spirv.artifact_hash == 'a'.repeat(64)
	} else {
		assert false, 'target spirv not found'
	}
	assert metadata.target('metal') == none
}

fn test_metadata_entry_point_accessor() {
	metadata := metadata_fixture()
	if main := metadata.entry_point('main') {
		assert main.stage == 'compute'
		assert main.workgroup_size == [u32(8), 8, 1]
		assert main.resources.len == 2
		assert main.required_capabilities == ['shaderInt64']
	} else {
		assert false, 'entry point main not found'
	}
	assert metadata.entry_point('missing') == none
}

fn test_decode_metadata_rejects_unsupported_schema_version() {
	mut metadata := metadata_fixture()
	metadata.schema_version = metadata_schema_version + 1
	if _ := decode_metadata(metadata.encode()) {
		assert false, 'an unsupported schema version was accepted'
	} else {
		assert err.msg().contains('unsupported compute metadata schema version')
	}
}

fn test_decode_metadata_rejects_duplicate_entry_point() {
	mut metadata := metadata_fixture()
	metadata.entry_points << EntryPointInfo{
		name:  'main'
		stage: 'fragment'
	}
	if _ := decode_metadata(metadata.encode()) {
		assert false, 'a duplicate entry point was accepted'
	} else {
		assert err.msg().contains('duplicate entry point main')
	}
}
