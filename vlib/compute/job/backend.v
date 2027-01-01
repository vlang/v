module job

import compute

// JobBackend is the implementation contract behind a JobDevice. Buffers and
// jobs are identified by integer handles owned by the backend. A backend
// runs a job's passes in order and may pause a pass with `.need_input` to
// request host-supplied buffer data before it can continue.
pub interface JobBackend {
	name() string
	info() compute.DeviceInfo
	job_capabilities() []JobCapability
	read_buffer(id int, offset int, size int) ![]u8
mut:
	create_buffer(size int, usage compute.BufferUsage) !int
	destroy_buffer(id int) !
	write_buffer(id int, offset int, data []u8) !
	begin_job(meta JobMetadata) !int
	launch_pass(job_id int, pass_index int, bindings []PassBinding, threads []u32) !JobStep
	end_job(job_id int) !
	close() !
}
