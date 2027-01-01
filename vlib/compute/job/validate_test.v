module job

import compute

fn validate_job_metadata_fixture() JobMetadata {
	return JobMetadata{
		schema_version: job_metadata_schema_version
		name:           'valid_job'
		buffers:        [
			BufferSpec{
				name:  'input'
				size:  16
				usage: compute.BufferUsage.storage
			},
			BufferSpec{
				name:  'output'
				size:  16
				usage: compute.BufferUsage.storage
			},
		]
		passes:         [
			PassDesc{
				name:                  'first'
				entry:                 'main'
				bindings:              [
					BindingDesc{
						buffer: 'input'
						offset: 0
						size:   16
						access: 'read'
					},
					BindingDesc{
						buffer: 'output'
						offset: 0
						size:   16
						access: 'write'
					},
				]
				threads:               [
					u32(1),
					1,
					1,
				]
				required_capabilities: []
			},
		]
	}
}

fn assert_job_metadata_rejected(meta JobMetadata, label string) {
	if _ := validate_job_metadata(meta) {
		assert false, 'expected validate_job_metadata to reject ${label}'
	}
}

fn test_validate_job_metadata_accepts_valid_metadata() ! {
	validate_job_metadata(validate_job_metadata_fixture())!
}

fn test_validate_job_metadata_rejects_bad_schema_version() {
	mut meta := validate_job_metadata_fixture()
	meta.schema_version = job_metadata_schema_version + 1
	assert_job_metadata_rejected(meta, 'bad schema version')
}

fn test_validate_job_metadata_rejects_empty_name() {
	mut meta := validate_job_metadata_fixture()
	meta.name = ''
	assert_job_metadata_rejected(meta, 'empty name')
}

fn test_validate_job_metadata_rejects_no_buffers() {
	mut meta := validate_job_metadata_fixture()
	meta.buffers = []BufferSpec{}
	assert_job_metadata_rejected(meta, 'no buffers')
}

fn test_validate_job_metadata_rejects_duplicate_buffer_names() {
	mut meta := validate_job_metadata_fixture()
	meta.buffers << BufferSpec{
		name:  'input'
		size:  8
		usage: compute.BufferUsage.staging
	}
	assert_job_metadata_rejected(meta, 'duplicate buffer names')
}

fn test_validate_job_metadata_rejects_zero_buffer_size() {
	mut meta := validate_job_metadata_fixture()
	meta.buffers[0].size = 0
	assert_job_metadata_rejected(meta, 'zero buffer size')
}

fn test_validate_job_metadata_rejects_no_passes() {
	mut meta := validate_job_metadata_fixture()
	meta.passes = []PassDesc{}
	assert_job_metadata_rejected(meta, 'no passes')
}

fn test_validate_job_metadata_rejects_duplicate_pass_names() {
	mut meta := validate_job_metadata_fixture()
	meta.passes << PassDesc{
		name:     'first'
		entry:    'other'
		bindings: []
		threads:  [u32(1), 1, 1]
	}
	assert_job_metadata_rejected(meta, 'duplicate pass names')
}

fn test_validate_job_metadata_rejects_empty_entry() {
	mut meta := validate_job_metadata_fixture()
	meta.passes[0].entry = ''
	assert_job_metadata_rejected(meta, 'empty entry')
}

fn test_validate_job_metadata_rejects_empty_threads() {
	mut meta := validate_job_metadata_fixture()
	meta.passes[0].threads = []u32{}
	assert_job_metadata_rejected(meta, 'empty threads')
}

fn test_validate_job_metadata_rejects_zero_thread() {
	mut meta := validate_job_metadata_fixture()
	meta.passes[0].threads = [u32(1), 0, 1]
	assert_job_metadata_rejected(meta, 'zero thread count')
}

fn test_validate_job_metadata_rejects_unknown_binding_buffer() {
	mut meta := validate_job_metadata_fixture()
	meta.passes[0].bindings[0].buffer = 'missing'
	assert_job_metadata_rejected(meta, 'binding to unknown buffer')
}

fn test_validate_job_metadata_rejects_zero_binding_size() {
	mut meta := validate_job_metadata_fixture()
	meta.passes[0].bindings[0].size = 0
	assert_job_metadata_rejected(meta, 'zero binding size')
}

fn test_validate_job_metadata_rejects_binding_range_overflow() {
	mut meta := validate_job_metadata_fixture()
	meta.passes[0].bindings[0].offset = 8
	meta.passes[0].bindings[0].size = 16
	assert_job_metadata_rejected(meta, 'binding range beyond buffer')
}

fn test_validate_job_metadata_rejects_bad_access() {
	mut meta := validate_job_metadata_fixture()
	meta.passes[0].bindings[0].access = 'execute'
	assert_job_metadata_rejected(meta, 'bad access string')
}
