module job

import compute

// JobDeviceV2 is the host-side entry point for v2 jobs: first-class
// textures/samplers/uniforms, async futures and fences, streaming sessions,
// priority/prefetch host feedback, and explicit pass dependency graphs.
//
// A single JobDeviceV2 executes one job or frame at a time; callers who need
// concurrent submissions must synchronize access or use separate devices.
pub struct JobDeviceV2 {
mut:
	backend JobBackendV2
}

// new_job_device_v2 wraps `backend` in a v2 job device.
pub fn new_job_device_v2(backend JobBackendV2) JobDeviceV2 {
	return JobDeviceV2{
		backend: backend
	}
}

// info returns the backend's device description.
pub fn (d JobDeviceV2) info() compute.DeviceInfo {
	return d.backend.info()
}

// supports reports whether the backend advertises `cap`.
pub fn (d JobDeviceV2) supports(cap JobCapability) bool {
	return cap in d.backend.job_capabilities()
}

// run validates and executes a v2 job synchronously, returning buffers and
// textures. `resolver` may be `none` when no pass requests host feedback;
// for non-blocking execution use `run_async`.
pub fn (mut d JobDeviceV2) run(meta JobMetadataV2, inputs map[string][]u8,
	resolver ?Resolver) !JobResultV2 {
	future := d.run_async(meta, inputs, resolver)!
	return future.wait()
}

// run_async starts a validated v2 job on a worker and returns a JobFuture
// immediately, without blocking the host thread. Callers can wait on the
// whole job with `future.wait()` or on individual passes with fences.
// `resolver` may be `none` when no pass requests host feedback.
pub fn (mut d JobDeviceV2) run_async(meta JobMetadataV2, inputs map[string][]u8,
	resolver ?Resolver) !JobFuture {
	validate_job_metadata_v2(meta)!
	order := topological_pass_order(meta)!
	future := new_job_future(meta.passes)
	go run_v2_worker(d.backend, meta, order, inputs, resolver, future)
	return *future
}

fn run_v2_worker(backend JobBackendV2, meta JobMetadataV2, order []int,
	inputs map[string][]u8, resolver ?Resolver, future &JobFuture) {
	mut fut := *future
	res := allocate_v2_resources(backend, meta, inputs) or {
		fut.fail(err.msg())
		return
	}
	defer {
		release_v2_resources(backend, meta, res)
	}
	result := execute_v2_passes(backend, meta, order, res, resolver, map[string]int{}, future) or {
		fut.fail(err.msg())
		return
	}
	fut.succeed(result)
}

// begin_session validates `meta` and allocates buffers, textures, samplers,
// and backend job state once. Use `submit_frame` to run frames against the
// same allocations, then `end_session` to release them.
pub fn (mut d JobDeviceV2) begin_session(meta JobMetadataV2) !&JobSession {
	validate_job_metadata_v2(meta)!
	order := topological_pass_order(meta)!
	res := allocate_v2_resources(d.backend, meta, map[string][]u8{})!
	return &JobSession{
		meta:      meta
		order:     order
		resources: res
		frame:     0
	}
}

// submit_frame uploads only the supplied frame changes (full resources or
// partial slices, routed through ring slots when declared) and launches the
// job's passes asynchronously. Metadata is not re-validated and allocations
// are reused.
pub fn (mut d JobDeviceV2) submit_frame(mut session JobSession, frame FrameInput,
	resolver ?Resolver) !JobFuture {
	future := new_job_future(session.meta.passes)
	upload_frame(d.backend, mut session, frame) or {
		future.fail(err.msg())
		return *future
	}
	mut ring_offsets := map[string]int{}
	for stream in session.meta.streams {
		offset := slot_offset(session.frame, stream.ring_slots, stream.stride)
		d.backend.set_ring_offset(stream.buffer, offset) or {
			future.fail(err.msg())
			return *future
		}
		ring_offsets[stream.buffer] = offset
	}
	session.frame++
	go run_v2_session_worker(d.backend, session.meta, session.order, session.resources,
		resolver, ring_offsets, future)
	return *future
}

fn run_v2_session_worker(backend JobBackendV2, meta JobMetadataV2, order []int,
	res V2Resources, resolver ?Resolver, ring_offsets map[string]int, future &JobFuture) {
	mut fut := *future
	result := execute_v2_passes(backend, meta, order, res, resolver, ring_offsets, future) or {
		fut.fail(err.msg())
		return
	}
	fut.succeed(result)
}

// end_session ends the backend job and releases its persistent resources.
pub fn (mut d JobDeviceV2) end_session(mut session JobSession) ! {
	release_v2_resources(d.backend, session.meta, session.resources)
}
