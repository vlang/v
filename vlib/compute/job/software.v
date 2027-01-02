module job

import compute

// SoftwareJobBuffer is one host-memory allocation owned by
// SoftwareJobBackend.
struct SoftwareJobBuffer {
	data  []u8
	usage compute.BufferUsage
}

// SoftwareJobBackend implements JobBackend entirely in host memory. It
// stages bytes between buffers and simulates the pass-launch protocol, but
// it never executes passes: it does not modify buffer contents, and it
// reports `multi_pass` and `host_feedback` only as the simulation
// capabilities described below.
pub struct SoftwareJobBackend {
mut:
	buffers  map[int]SoftwareJobBuffer
	jobs     map[int]JobMetadata
	launched map[string]bool
	next_id  int
	next_job int
}

// new_software_job_backend returns an empty host-memory job backend.
pub fn new_software_job_backend() &SoftwareJobBackend {
	return &SoftwareJobBackend{
		buffers:  map[int]SoftwareJobBuffer{}
		jobs:     map[int]JobMetadata{}
		launched: map[string]bool{}
		next_id:  1
		next_job: 1
	}
}

// name returns the backend name.
pub fn (b &SoftwareJobBackend) name() string {
	return 'software'
}

// info describes the host-memory device this backend exposes.
pub fn (b &SoftwareJobBackend) info() compute.DeviceInfo {
	return compute.DeviceInfo{
		name:         'software'
		backend:      'software'
		capabilities: [compute.Capability.host_memory]
	}
}

// job_capabilities reports the pass-launch simulation this backend offers:
// it can launch passes in order and can pause a pass for host feedback.
pub fn (b &SoftwareJobBackend) job_capabilities() []JobCapability {
	return [.multi_pass, .host_feedback]
}

fn (b &SoftwareJobBackend) buffer_at(id int) !SoftwareJobBuffer {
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

// read_buffer returns a copy of `size` bytes starting at `offset`, so
// callers cannot mutate backend memory through the result.
pub fn (b &SoftwareJobBackend) read_buffer(id int, offset int, size int) ![]u8 {
	buffer := b.buffer_at(id)!
	check_job_range('read', offset, size, buffer.data.len)!
	return buffer.data[offset..offset + size].clone()
}

// create_buffer allocates a zeroed host-memory buffer and returns its id.
pub fn (mut b SoftwareJobBackend) create_buffer(size int, usage compute.BufferUsage) !int {
	if size <= 0 {
		return error('job: buffer size must be positive, got ${size}')
	}
	id := b.next_id
	b.next_id++
	b.buffers[id] = SoftwareJobBuffer{
		data:  []u8{len: size}
		usage: usage
	}
	return id
}

// destroy_buffer releases the buffer with `id`.
pub fn (mut b SoftwareJobBackend) destroy_buffer(id int) ! {
	if id !in b.buffers {
		return error('job: unknown buffer id ${id}')
	}
	b.buffers.delete(id)
}

// write_buffer copies `data` into the buffer starting at `offset`.
pub fn (mut b SoftwareJobBackend) write_buffer(id int, offset int, data []u8) ! {
	mut buffer := b.buffer_at(id)!
	check_job_range('write', offset, data.len, buffer.data.len)!
	copy(mut buffer.data[offset..offset + data.len], data)
}

// begin_job validates `meta`, stores it as the state of a new job, and
// returns the job id.
pub fn (mut b SoftwareJobBackend) begin_job(meta JobMetadata) !int {
	validate_job_metadata(meta)!
	id := b.next_job
	b.next_job++
	b.jobs[id] = meta
	return id
}

// end_job drops the state of the job with `job_id`.
pub fn (mut b SoftwareJobBackend) end_job(job_id int) ! {
	if job_id !in b.jobs {
		return error('job: unknown job id ${job_id}')
	}
	b.jobs.delete(job_id)
	for key in b.launched.keys() {
		if key.starts_with('${job_id}:') {
			b.launched.delete(key)
		}
	}
}

// launch_pass simulates one pass launch of an open job.
//
// Simulation rule: a pass whose `required_capabilities` contains
// 'host_feedback' returns `.need_input` with a request of kind 'feedback'
// and payload equal to the pass name bytes on its FIRST launch only; a
// later launch of the same pass in the same job returns `.done`. All other
// passes return `.done` immediately. The software backend never modifies
// buffer contents and never returns `.failed`; the validation errors above
// are returned as errors instead.
pub fn (mut b SoftwareJobBackend) launch_pass(job_id int, pass_index int, bindings []PassBinding,
	threads []u32) !JobStep {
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
	if 'host_feedback' in pass.required_capabilities {
		key := '${job_id}:${pass_index}'
		if key !in b.launched {
			b.launched[key] = true
			return JobStep{
				kind:    .need_input
				request: HostRequest{
					kind:    'feedback'
					payload: pass.name.bytes()
				}
			}
		}
	}
	return JobStep{
		kind: .done
	}
}

// close drops every host-memory object the backend owns.
pub fn (mut b SoftwareJobBackend) close() ! {
	b.buffers.clear()
	b.jobs.clear()
	b.launched.clear()
}
