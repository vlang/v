module job

// validate_job_metadata checks that job metadata is complete enough for a
// host to allocate its buffers and launch its passes safely.
pub fn validate_job_metadata(meta JobMetadata) ! {
	if meta.schema_version != job_metadata_schema_version {
		return error('unsupported job metadata schema version ${meta.schema_version}; ' +
			'expected ${job_metadata_schema_version}')
	}
	if meta.name == '' {
		return error('job metadata: name is empty')
	}
	if meta.buffers.len == 0 {
		return error('job metadata ${meta.name}: no buffers')
	}
	mut buffer_sizes := map[string]u64{}
	for buffer in meta.buffers {
		if buffer.name in buffer_sizes {
			return error('job metadata ${meta.name}: duplicate buffer ${buffer.name}')
		}
		if buffer.size == 0 {
			return error('job metadata ${meta.name}: buffer ${buffer.name} has size 0')
		}
		buffer_sizes[buffer.name] = buffer.size
	}
	if meta.passes.len == 0 {
		return error('job metadata ${meta.name}: no passes')
	}
	mut pass_names := map[string]bool{}
	for pass in meta.passes {
		if pass.name in pass_names {
			return error('job metadata ${meta.name}: duplicate pass ${pass.name}')
		}
		pass_names[pass.name] = true
		if pass.entry == '' {
			return error('job metadata ${meta.name}: pass ${pass.name} has no entry')
		}
		if pass.threads.len == 0 {
			return error('job metadata ${meta.name}: pass ${pass.name} has no threads')
		}
		for count in pass.threads {
			if count == 0 {
				return error('job metadata ${meta.name}: pass ${pass.name} has a thread count of 0')
			}
		}
		for binding in pass.bindings {
			buffer_size := buffer_sizes[binding.buffer] or {
				return error('job metadata ${meta.name}: pass ${pass.name} binds unknown buffer ${binding.buffer}')
			}
			if binding.size == 0 {
				return error('job metadata ${meta.name}: pass ${pass.name} binding for buffer ${binding.buffer} has size 0')
			}
			if binding.offset > buffer_size || binding.size > buffer_size - binding.offset {
				return error('job metadata ${meta.name}: pass ${pass.name} binding for buffer ${binding.buffer} ' +
					'range ${binding.offset}..${binding.offset + binding.size} exceeds buffer size ${buffer_size}')
			}
			if binding.access !in ['read', 'write', 'readWrite'] {
				return error('job metadata ${meta.name}: pass ${pass.name} binding for buffer ${binding.buffer} ' +
					'has unsupported access ${binding.access}')
			}
		}
	}
}
