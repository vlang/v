module job

// v1_view returns the v1-compatible view of a v2 metadata document.
pub fn (m JobMetadataV2) v1_view() JobMetadata {
	mut passes := []PassDesc{cap: m.passes.len}
	for pass in m.passes {
		passes << PassDesc{
			name:                  pass.name
			entry:                 pass.entry
			bindings:              pass.bindings
			threads:               pass.threads
			required_capabilities: pass.required_capabilities
		}
	}
	return JobMetadata{
		schema_version:        job_metadata_schema_version
		name:                  m.name
		source:                m.source
		profile:               m.profile
		target:                m.target
		buffers:               m.buffers
		passes:                passes
		required_capabilities: m.required_capabilities
	}
}

// validate_job_metadata_v2 checks v1 constraints plus v2 resources, streams,
// resource bindings, and pass dependency names. It does not check DAG cycles;
// use topological_pass_order for that.
pub fn validate_job_metadata_v2(meta JobMetadataV2) ! {
	if meta.schema_version != job_metadata_v2_schema_version {
		return error('unsupported job metadata schema version ${meta.schema_version}; ' +
			'expected ${job_metadata_v2_schema_version}')
	}
	validate_job_metadata(meta.v1_view())!

	mut texture_sizes := map[string]int{}
	for tex in meta.textures {
		if tex.name in texture_sizes {
			return error('job metadata ${meta.name}: duplicate texture ${tex.name}')
		}
		size := tex.byte_size() or { return error('job metadata ${meta.name}: ${err.msg()}') }
		texture_sizes[tex.name] = size
	}
	mut sampler_names := map[string]bool{}
	for sampler in meta.samplers {
		if sampler.name in sampler_names {
			return error('job metadata ${meta.name}: duplicate sampler ${sampler.name}')
		}
		sampler_names[sampler.name] = true
		if sampler.filter !in [.nearest, .linear] {
			return error('job metadata ${meta.name}: sampler ${sampler.name} has unsupported filter')
		}
		if sampler.address !in [.clamp_to_edge, .repeat, .mirror_repeat] {
			return error('job metadata ${meta.name}: sampler ${sampler.name} has unsupported address mode')
		}
	}
	mut uniform_sizes := map[string]int{}
	for uniform in meta.uniforms {
		if uniform.name in uniform_sizes {
			return error('job metadata ${meta.name}: duplicate uniform ${uniform.name}')
		}
		if uniform.size <= 0 {
			return error('job metadata ${meta.name}: uniform ${uniform.name} has size ${uniform.size}')
		}
		uniform_sizes[uniform.name] = uniform.size
	}

	mut buffer_sizes := map[string]u64{}
	for buffer in meta.buffers {
		if buffer.size > u64(max_int) {
			return error('job metadata ${meta.name}: buffer ${buffer.name} size ${buffer.size} ' +
				'exceeds the host addressable range')
		}
		buffer_sizes[buffer.name] = buffer.size
	}
	mut stream_buffers := map[string]bool{}
	for stream in meta.streams {
		if stream.buffer !in buffer_sizes {
			return error('job metadata ${meta.name}: stream references unknown buffer ${stream.buffer}')
		}
		if stream.buffer in stream_buffers {
			return error('job metadata ${meta.name}: duplicate stream for buffer ${stream.buffer}')
		}
		if stream.ring_slots < 1 {
			return error('job metadata ${meta.name}: stream for ${stream.buffer} has ${stream.ring_slots} ring slots')
		}
		if stream.stride < 0 || (stream.stride > 0 && u64(stream.stride) > buffer_sizes[stream.buffer]) {
			return error('job metadata ${meta.name}: stream stride ${stream.stride} is out of range for ${stream.buffer}')
		}
		if stream.ring_slots > 1 && stream.stride > 0 {
			required := u64(stream.ring_slots) * u64(stream.stride)
			if required > buffer_sizes[stream.buffer] {
				return error('job metadata ${meta.name}: ${stream.ring_slots} ring slots of ' +
					'${stream.stride} bytes exceed buffer ${stream.buffer} size ${buffer_sizes[stream.buffer]}')
			}
		}
		stream_buffers[stream.buffer] = true
	}

	mut pass_names := map[string]bool{}
	for pass in meta.passes {
		pass_names[pass.name] = true
	}
	for pass in meta.passes {
		for dep in pass.depends_on {
			if dep !in pass_names {
				return error('job metadata ${meta.name}: pass ${pass.name} depends on unknown pass ${dep}')
			}
			if dep == pass.name {
				return error('job metadata ${meta.name}: pass ${pass.name} depends on itself')
			}
		}
		for resource in pass.resources {
			match resource.kind {
				.texture {
					if resource.name !in texture_sizes {
						return error('job metadata ${meta.name}: pass ${pass.name} binds unknown texture ${resource.name}')
					}
				}
				.sampler {
					if resource.name !in sampler_names {
						return error('job metadata ${meta.name}: pass ${pass.name} binds unknown sampler ${resource.name}')
					}
				}
				.uniform {
					if resource.name !in uniform_sizes {
						return error('job metadata ${meta.name}: pass ${pass.name} binds unknown uniform ${resource.name}')
					}
				}
			}
		}
		for prefetch in pass.prefetch {
			if prefetch !in buffer_sizes && prefetch !in texture_sizes {
				return error('job metadata ${meta.name}: pass ${pass.name} prefetches unknown resource ${prefetch}')
			}
		}
	}
}
