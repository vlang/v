module vulkan

$if vulkan ? {
	import compute
	import compute.job
	import compute.vulkan

	// VulkanJobBackend implements job.JobBackend on top of compute.vulkan.
	// Buffers are tracked locally as compute.Buffer handles; jobs are kept in
	// a map keyed by an integer id.
	pub struct VulkanJobBackend {
	mut:
		device        compute.Device
		buffers       map[int]compute.Buffer
		next_id       int
		jobs          map[int]job.JobMetadata
		next_job      int
		closed        bool
		textures      map[int]compute.Texture
		samplers      map[int]compute.Sampler
		uniforms      map[string][]u8
		fences        map[string]bool
		ring_offsets  map[string]int
		next_texture  int
		next_sampler  int
		texture_names map[string]int
		sampler_names map[string]int
		jobs_v2       map[int]job.JobMetadataV2
	}

	// new_vulkan_job_backend creates a Vulkan device and stores it.
	pub fn new_vulkan_job_backend() !&VulkanJobBackend {
		device := compute.vulkan.new_device()!
		return &VulkanJobBackend{
			device:        device
			buffers:       map[int]compute.Buffer{}
			next_id:       1
			jobs:          map[int]job.JobMetadata{}
			next_job:      1
			closed:        false
			textures:      map[int]compute.Texture{}
			samplers:      map[int]compute.Sampler{}
			uniforms:      map[string][]u8{}
			fences:        map[string]bool{}
			ring_offsets:  map[string]int{}
			next_texture:  1
			next_sampler:  1
			texture_names: map[string]int{}
			sampler_names: map[string]int{}
			jobs_v2:       map[int]job.JobMetadataV2{}
		}
	}

	// name returns the backend name.
	pub fn (b &VulkanJobBackend) name() string {
		return 'vulkan'
	}

	// info describes the Vulkan compute device this backend exposes.
	pub fn (b &VulkanJobBackend) info() compute.DeviceInfo {
		return b.device.info()
	}

	// job_capabilities reports the pass-launch features the Vulkan backend
	// offers.
	pub fn (b &VulkanJobBackend) job_capabilities() []job.JobCapability {
		return [job.JobCapability.multi_pass, job.JobCapability.host_feedback]
	}

	fn (b &VulkanJobBackend) buffer_at(id int) !compute.Buffer {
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
	pub fn (b &VulkanJobBackend) read_buffer(id int, offset int, size int) ![]u8 {
		buf := b.buffer_at(id)!
		data := buf.download()!
		check_job_range('read', offset, size, data.len)!
		return data[offset..offset + size].clone()
	}

	// create_buffer allocates a device buffer and returns its id.
	pub fn (mut b VulkanJobBackend) create_buffer(size int, usage compute.BufferUsage) !int {
		buf := b.device.buffer(size, usage)!
		id := b.next_id
		b.next_id++
		b.buffers[id] = buf
		return id
	}

	// destroy_buffer releases the buffer with `id`.
	pub fn (mut b VulkanJobBackend) destroy_buffer(id int) ! {
		if id !in b.buffers {
			return error('job: unknown buffer id ${id}')
		}
		mut buf := b.buffers[id]
		buf.release()!
		b.buffers.delete(id)
	}

	// write_buffer copies `data` into the buffer starting at `offset`.
	pub fn (mut b VulkanJobBackend) write_buffer(id int, offset int, data []u8) ! {
		if id !in b.buffers {
			return error('job: unknown buffer id ${id}')
		}
		mut buf := b.buffers[id]
		mut current := buf.download()!
		check_job_range('write', offset, data.len, current.len)!
		copy(mut current[offset..offset + data.len], data)
		buf.upload(current)!
		b.buffers[id] = buf
	}

	// begin_job validates `meta`, stores it, and returns the job id.
	pub fn (mut b VulkanJobBackend) begin_job(meta job.JobMetadata) !int {
		job.validate_job_metadata(meta)!
		id := b.next_job
		b.next_job++
		b.jobs[id] = meta
		return id
	}

	// end_job drops the state of the job with `job_id`.
	pub fn (mut b VulkanJobBackend) end_job(job_id int) ! {
		if job_id !in b.jobs {
			return error('job: unknown job id ${job_id}')
		}
		b.jobs.delete(job_id)
		b.jobs_v2.delete(job_id)
	}

	fn pad_threads(threads []u32) []u32 {
		mut out := threads.clone()
		for out.len < 3 {
			out << u32(1)
		}
		if out.len == 0 {
			out = [u32(1), u32(1), u32(1)]
		}
		return out
	}

	// launch_pass runs one pass of an open job through the Vulkan backend.
	// The Vulkan backend has no host-feedback channel in v1, so a successful
	// launch always reports `.done`.
	pub fn (mut b VulkanJobBackend) launch_pass(job_id int, pass_index int,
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
				return error('job: binding index ${binding.index} is out of range for pass ' +
					'${pass.name} with ${pass.bindings.len} bindings')
			}
		}

		// Build a synthetic program metadata document from the job metadata.
		mut resources := []compute.ResourceInfo{}
		for i, binding in pass.bindings {
			resources << compute.ResourceInfo{
				name:         binding.buffer
				kind:         'storageBuffer'
				access:       binding.access
				group_or_set: 0
				binding:      i
				minimum_size: binding.size
			}
		}
		v2 := b.jobs_v2[job_id]
		if pass_index < v2.passes.len {
			for i, resource in v2.passes[pass_index].resources {
				match resource.kind {
					.texture {
						if resource.name !in b.texture_names {
							return job.JobStep{ kind: .failed, message: 'vulkan: unknown v2 texture ${resource.name}' }
						}
						resources << compute.ResourceInfo{
							name:         resource.name
							kind:         'storageTexture'
							access:       'readWrite'
							group_or_set: 0
							binding:      pass.bindings.len + i
						}
					}
					.sampler {
						if resource.name !in b.sampler_names {
							return job.JobStep{ kind: .failed, message: 'vulkan: unknown v2 sampler ${resource.name}' }
						}
						resources << compute.ResourceInfo{
							name:         resource.name
							kind:         'sampler'
							access:       'read'
							group_or_set: 0
							binding:      pass.bindings.len + i
						}
					}
					.uniform {}
				}
			}
		}
		padded := pad_threads(pass.threads)
		mut targets := []compute.TargetInfo{}
		targets << compute.TargetInfo{
			format:        'spirv'
			profile:       meta.profile
			artifact_path: 'shader.spv'
		}
		mut entry_points := []compute.EntryPointInfo{}
		entry_points << compute.EntryPointInfo{
			name:           pass.entry
			stage:          'compute'
			workgroup_size: padded
			resources:      resources
		}
		mut metadata := compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'spirv'
				compiler: 'vulkan'
			}
			targets:        targets
			entry_points:   entry_points
			base_dir:       '.'
		}
		_ = metadata

		prog := b.device.program(metadata) or {
			return job.JobStep{
				kind:    .failed
				message: err.msg()
			}
		}
		pipeline := b.device.pipeline(prog, pass.entry) or {
			return job.JobStep{
				kind:    .failed
				message: err.msg()
			}
		}

		mut cb := b.device.command_buffer()
		cb.begin_compute_pass() or {
			return job.JobStep{ kind: .failed, message: err.msg() }
		}
		cb.set_pipeline(pipeline) or {
			return job.JobStep{ kind: .failed, message: err.msg() }
		}
		for binding in bindings {
			binding_desc := pass.bindings[binding.index]
			buf := b.buffers[binding.buffer_id]
			cb.bind_buffer(binding_desc.buffer, buf) or {
				return job.JobStep{ kind: .failed, message: err.msg() }
			}
		}
		if pass_index < v2.passes.len {
			for resource in v2.passes[pass_index].resources {
				match resource.kind {
					.texture {
						cb.bind_texture(resource.name, b.textures[b.texture_names[resource.name]]) or {
							return job.JobStep{ kind: .failed, message: err.msg() }
						}
					}
					.sampler {
						cb.bind_sampler(resource.name, b.samplers[b.sampler_names[resource.name]]) or {
							return job.JobStep{ kind: .failed, message: err.msg() }
						}
					}
					.uniform {}
				}
			}
		}
		cb.dispatch(pad_threads(threads)) or {
			return job.JobStep{ kind: .failed, message: err.msg() }
		}
		cb.end_compute_pass() or {
			return job.JobStep{ kind: .failed, message: err.msg() }
		}

		mut event := b.device.submit(mut cb) or {
			return job.JobStep{ kind: .failed, message: err.msg() }
		}
		event.wait() or {
			return job.JobStep{ kind: .failed, message: err.msg() }
		}

		return job.JobStep{ kind: .done }
	}

	// close releases the device.
	pub fn (mut b VulkanJobBackend) close() ! {
		b.device.close()!
		b.buffers.clear()
		b.jobs.clear()
		b.closed = true
	}
}
