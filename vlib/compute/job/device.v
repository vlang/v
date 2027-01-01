module job

import compute

// JobDevice is the host-side entry point for jobs: it owns a JobBackend and
// runs validated job metadata against it.
pub struct JobDevice {
mut:
	backend JobBackend
}

// new_job_device wraps `backend` in a JobDevice.
pub fn new_job_device(backend JobBackend) JobDevice {
	return JobDevice{
		backend: backend
	}
}

// info returns the backend's device description.
pub fn (d JobDevice) info() compute.DeviceInfo {
	return d.backend.info()
}

// supports reports whether the backend advertises `cap`.
pub fn (d JobDevice) supports(cap JobCapability) bool {
	return cap in d.backend.job_capabilities()
}

// run validates `meta`, allocates its buffers, uploads `inputs`, and launches
// each pass in order. A pass that returns `.need_input` is paused: `resolver`
// supplies the requested buffer data, which is written into the existing
// buffers, and the same pass is launched again. A `.failed` step aborts the
// job with its message. After all passes complete, every buffer is read back
// into the returned JobResult. The job is always ended once it has begun.
pub fn (mut d JobDevice) run(meta JobMetadata, inputs map[string][]u8, resolver Resolver) !JobResult {
	validate_job_metadata(meta)!
	job_id := d.backend.begin_job(meta)!
	defer {
		d.backend.end_job(job_id) or {}
	}
	mut buffer_ids := map[string]int{}
	for spec in meta.buffers {
		id := d.backend.create_buffer(int(spec.size), spec.usage)!
		buffer_ids[spec.name] = id
	}
	for spec in meta.buffers {
		if spec.name in inputs {
			d.backend.write_buffer(buffer_ids[spec.name], 0, inputs[spec.name])!
		}
	}
	for pass_index, pass in meta.passes {
		mut bindings := []PassBinding{}
		for binding_index, binding in pass.bindings {
			buffer_id := buffer_ids[binding.buffer] or {
				return error('job ${meta.name}: pass ${pass.name} binds unknown buffer ${binding.buffer}')
			}
			bindings << PassBinding{
				buffer_id: buffer_id
				index:     binding_index
			}
		}
		mut resumes := 0
		for {
			step := d.backend.launch_pass(job_id, pass_index, bindings, pass.threads)!
			match step.kind {
				.done {
					break
				}
				.failed {
					return error(step.message)
				}
				.need_input {
					resumes++
					if resumes > 1024 {
						return error('job ${meta.name}: pass ${pass.name} exceeded 1024 host-feedback resumes')
					}
					input := resolver.resolve(step.request.kind, step.request.payload)!
					for name, data in input.buffers {
						buffer_id := buffer_ids[name] or {
							return error('job ${meta.name}: resolver supplied unknown buffer ${name}')
						}
						d.backend.write_buffer(buffer_id, 0, data)!
					}
				}
			}
		}
	}
	mut result := JobResult{
		buffers: map[string][]u8{}
	}
	for spec in meta.buffers {
		id := buffer_ids[spec.name] or {
			return error('job ${meta.name}: unknown buffer ${spec.name}')
		}
		result.buffers[spec.name] = d.backend.read_buffer(id, 0, int(spec.size))!
	}
	return result
}
