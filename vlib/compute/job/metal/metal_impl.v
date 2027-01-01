module metal

$if macos && arm64 {
	import compute
	import compute.job

	// MetalJobBackend implements job.JobBackend on top of the Metal bridge.
	// Buffers are host-staging byte slices; jobs are kept in a map keyed by
	// an integer id.
	pub struct MetalJobBackend {
	mut:
		buffers      map[int][]u8
		next_id      int
		jobs         map[int]job.JobMetadata
		next_job     int
		closed       bool
		uniforms     map[string][]u8
		fences       map[string]bool
		ring_offsets map[string]int
		staged       job.StagedResourceStore
		jobs_v2      map[int]job.JobMetadataV2
	}

	// new_metal_job_backend returns an empty Metal job backend. No device
	// probe is performed; availability is checked when a pass is launched.
	pub fn new_metal_job_backend() !&MetalJobBackend {
		return &MetalJobBackend{
			buffers:      map[int][]u8{}
			next_id:      1
			jobs:         map[int]job.JobMetadata{}
			next_job:     1
			closed:       false
			uniforms:     map[string][]u8{}
			fences:       map[string]bool{}
			ring_offsets: map[string]int{}
			staged:       job.new_staged_resource_store()
			jobs_v2:      map[int]job.JobMetadataV2{}
		}
	}

	// name returns the backend name.
	pub fn (b &MetalJobBackend) name() string {
		return 'metal'
	}

	// info describes the Metal compute device this backend exposes.
	pub fn (b &MetalJobBackend) info() compute.DeviceInfo {
		return compute.DeviceInfo{
			name:         'metal'
			backend:      'metal'
			capabilities: [compute.Capability.execute]
		}
	}

	// job_capabilities reports the pass-launch features the Metal backend
	// offers.
	pub fn (b &MetalJobBackend) job_capabilities() []job.JobCapability {
		return [job.JobCapability.multi_pass, job.JobCapability.host_feedback]
	}

	fn (b &MetalJobBackend) buffer_at(id int) ![]u8 {
		return b.buffers[id] or { return error('job: unknown buffer id ${id}') }
	}

	fn check_job_range(kind string, offset int, size int, capacity int) ! {
		if offset < 0 {
			return error('job: ${kind} offset ${offset} is negative')
		}
		if size < 0 {
			return error('job: ${kind} size ${size} is negative')
		}
		if offset + size > capacity {
			return error('job: ${kind} of ${size} bytes at offset ${offset} ' +
				'exceeds buffer size ${capacity}')
		}
	}

	// read_buffer returns a copy of `size` bytes starting at `offset`.
	pub fn (b &MetalJobBackend) read_buffer(id int, offset int, size int) ![]u8 {
		buffer := b.buffer_at(id)!
		check_job_range('read', offset, size, buffer.len)!
		return buffer[offset..offset + size].clone()
	}

	// create_buffer allocates a zeroed host-staging buffer and returns its id.
	pub fn (mut b MetalJobBackend) create_buffer(size int, usage compute.BufferUsage) !int {
		_ = usage
		if size <= 0 {
			return error('job: buffer size must be positive, got ${size}')
		}
		id := b.next_id
		b.next_id++
		b.buffers[id] = []u8{len: size}
		return id
	}

	// destroy_buffer releases the buffer with `id`.
	pub fn (mut b MetalJobBackend) destroy_buffer(id int) ! {
		if id !in b.buffers {
			return error('job: unknown buffer id ${id}')
		}
		b.buffers.delete(id)
	}

	// write_buffer copies `data` into the buffer starting at `offset`.
	pub fn (mut b MetalJobBackend) write_buffer(id int, offset int, data []u8) ! {
		if id !in b.buffers {
			return error('job: unknown buffer id ${id}')
		}
		buffer := b.buffers[id]
		check_job_range('write', offset, data.len, buffer.len)!
		mut target := b.buffers[id]
		copy(mut target[offset..offset + data.len], data)
		b.buffers[id] = target
	}

	// begin_job validates `meta`, stores it, and returns the job id.
	pub fn (mut b MetalJobBackend) begin_job(meta job.JobMetadata) !int {
		job.validate_job_metadata(meta)!
		id := b.next_job
		b.next_job++
		b.jobs[id] = meta
		return id
	}

	// end_job drops the state of the job with `job_id`.
	pub fn (mut b MetalJobBackend) end_job(job_id int) ! {
		if job_id !in b.jobs {
			return error('job: unknown job id ${job_id}')
		}
		b.jobs.delete(job_id)
		b.jobs_v2.delete(job_id)
	}

	fn (b &MetalJobBackend) v2_pass_resources(job_id int, pass_index int) !([][]u8, []u32, []u32) {
		mut tex_data := [][]u8{}
		mut tex_meta := []u32{}
		mut sampler_meta := []u32{}
		v2 := b.jobs_v2[job_id] or { return tex_data, tex_meta, sampler_meta }
		if pass_index >= v2.passes.len {
			return tex_data, tex_meta, sampler_meta
		}
		for resource in v2.passes[pass_index].resources {
			match resource.kind {
				.texture {
					id := b.staged.texture_names[resource.name] or {
						return error('metal: unknown v2 texture ${resource.name}')
					}
					spec := b.staged.textures[id]
					format_code := match spec.format {
						.rgba8_unorm { u32(0) }
						.rgba32_float { u32(1) }
						.r32_uint { u32(2) }
					}
					tex_data << b.staged.read_texture(id)!
					tex_meta << u32(spec.width)
					tex_meta << u32(spec.height)
					tex_meta << format_code
					tex_meta << u32(0)
				}
				.sampler {
					id := b.staged.sampler_names[resource.name] or {
						return error('metal: unknown v2 sampler ${resource.name}')
					}
					spec := b.staged.samplers[id]
					filter_code := if spec.filter == .nearest { u32(0) } else { u32(1) }
					address_code := match spec.address {
						.clamp_to_edge { u32(0) }
						.repeat { u32(1) }
						.mirror_repeat { u32(2) }
					}
					sampler_meta << filter_code
					sampler_meta << address_code
				}
				.uniform {}
			}
		}
		return tex_data, tex_meta, sampler_meta
	}

	// launch_pass runs one pass of an open job through the Metal bridge.
	pub fn (mut b MetalJobBackend) launch_pass(job_id int, pass_index int,
		bindings []job.PassBinding, threads []u32) !job.JobStep {
		meta := b.jobs[job_id] or { return error('job: unknown job id ${job_id}') }
		if pass_index < 0 || pass_index >= meta.passes.len {
			return error('job: pass index ${pass_index} out of range for job ${job_id} ' +
				'with ${meta.passes.len} passes')
		}
		pass := meta.passes[pass_index]
		for binding in bindings {
			if binding.buffer_id !in b.buffers {
				return error('job: unknown buffer id ${binding.buffer_id}')
			}
			if binding.index < 0 || binding.index >= pass.bindings.len {
				return error('job: binding index ${binding.index} out of range for pass ' +
					'${pass.name} with ${pass.bindings.len} bindings')
			}
		}
		mut buffers := [][]u8{}
		for binding in bindings {
			binding_desc := pass.bindings[binding.index]
			buf := b.buffers[binding.buffer_id]
			offset := int(binding_desc.offset)
			size := int(binding_desc.size)
			check_job_range('slice', offset, size, buf.len)!
			buffers << buf[offset..offset + size]
		}
		tex_data, tex_meta, sampler_meta := b.v2_pass_resources(job_id, pass_index)!
		mut state := []u32{len: 1024}
		metal_launch(meta.source, pass.entry, buffers, pass.threads, mut state, tex_data,
			tex_meta, sampler_meta)!
		status := state[0]
		payload_len := int(state[1])
		mut actual_len := payload_len
		if actual_len < 0 {
			actual_len = 0
		}
		if actual_len > 1022 {
			actual_len = 1022
		}
		mut payload_bytes := []u8{len: actual_len}
		for i in 0 .. actual_len {
			payload_bytes[i] = u8(state[2 + i])
		}
		payload_str := payload_bytes.bytestr()
		match status {
			0 {
				return job.JobStep{
					kind: .done
				}
			}
			1 {
				return job.JobStep{
					kind:    .need_input
					request: job.HostRequest{
						kind:    payload_str
						payload: []u8{}
					}
				}
			}
			2 {
				return job.JobStep{
					kind:    .failed
					message: payload_str
				}
			}
			else {
				return error('metal: unexpected state status ${status}')
			}
		}
	}

	// close drops every host-staging object the backend owns.
	pub fn (mut b MetalJobBackend) close() ! {
		b.buffers.clear()
		b.jobs.clear()
		b.jobs_v2.clear()
		b.closed = true
		b.staged.close()
		b.uniforms.clear()
		b.fences.clear()
		b.ring_offsets.clear()
	}
}
