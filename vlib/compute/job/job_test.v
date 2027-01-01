module job

import compute

fn job_metadata_fixture() JobMetadata {
	return JobMetadata{
		schema_version:        job_metadata_schema_version
		name:                  'two_pass'
		buffers:               [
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
		passes:                [
			PassDesc{
				name:                  'first'
				entry:                 'first_entry'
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
			PassDesc{
				name:                  'second'
				entry:                 'second_entry'
				bindings:              [
					BindingDesc{
						buffer: 'output'
						offset: 0
						size:   16
						access: 'readWrite'
					},
				]
				threads:               [
					u32(2),
					1,
					1,
				]
				required_capabilities: ['host_feedback']
			},
		]
		required_capabilities: ['multi_pass']
	}
}

fn test_job_metadata_round_trip_of_fields() {
	meta := job_metadata_fixture()
	assert meta.schema_version == job_metadata_schema_version
	assert meta.name == 'two_pass'
	assert meta.required_capabilities == ['multi_pass']
	assert meta.buffers.len == 2
	assert meta.buffers[0].name == 'input'
	assert meta.buffers[0].size == u64(16)
	assert meta.buffers[0].usage == compute.BufferUsage.storage
	assert meta.buffers[1].name == 'output'
	assert meta.passes.len == 2
	assert meta.passes[0].name == 'first'
	assert meta.passes[0].entry == 'first_entry'
	assert meta.passes[0].threads == [u32(1), 1, 1]
	assert meta.passes[0].bindings.len == 2
	assert meta.passes[0].bindings[0].buffer == 'input'
	assert meta.passes[0].bindings[0].offset == u64(0)
	assert meta.passes[0].bindings[0].size == u64(16)
	assert meta.passes[0].bindings[0].access == 'read'
	assert meta.passes[0].bindings[1].access == 'write'
	assert meta.passes[1].name == 'second'
	assert meta.passes[1].entry == 'second_entry'
	assert meta.passes[1].bindings[0].access == 'readWrite'
	assert meta.passes[1].required_capabilities == ['host_feedback']
}

fn test_job_step_and_host_request_construction() {
	step := JobStep{
		kind:    .need_input
		request: HostRequest{
			kind:    'feedback'
			payload: [u8(97), 98, 99]
		}
		message: 'waiting for host data'
	}
	assert step.kind == .need_input
	assert step.request.kind == 'feedback'
	assert step.request.payload == [u8(97), 98, 99]
	assert step.message == 'waiting for host data'
	done := JobStep{
		kind: .done
	}
	assert done.kind == .done
	assert done.request.kind == ''
	assert done.request.payload.len == 0
	failed := JobStep{
		kind:    .failed
		message: 'boom'
	}
	assert failed.kind == .failed
	assert failed.message == 'boom'
}

fn test_job_input_and_result_construction() {
	input := JobInput{
		buffers: {
			'input': [u8(1), 2, 3, 4]
		}
	}
	assert input.buffers['input'] == [u8(1), 2, 3, 4]
	result := JobResult{
		buffers: {
			'output': [u8(5), 6, 7, 8]
		}
	}
	assert result.buffers['output'] == [u8(5), 6, 7, 8]
}

fn test_job_capability_values() {
	assert JobCapability.multi_pass != JobCapability.host_feedback
}
