module cuda

$if !cuda ? {
	import compute
	import compute.job

	// CudaJobBackend is the stub type used when the CUDA backend is not
	// enabled. Its constructor succeeds so callers can probe support, but
	// every mutating operation reports that -d cuda is required.
	pub struct CudaJobBackend {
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

	// new_cuda_job_backend returns an empty (stub) backend.
	pub fn new_cuda_job_backend() !&CudaJobBackend {
		return &CudaJobBackend{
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
	pub fn (b &CudaJobBackend) name() string {
		return 'cuda'
	}

	// info describes the (unavailable) CUDA device.
	pub fn (b &CudaJobBackend) info() compute.DeviceInfo {
		return compute.DeviceInfo{
			name:         'cuda'
			backend:      'cuda'
			capabilities: [compute.Capability.execute]
		}
	}

	// job_capabilities reports the capabilities the real backend would offer.
	pub fn (b &CudaJobBackend) job_capabilities() []job.JobCapability {
		return [job.JobCapability.multi_pass, job.JobCapability.host_feedback]
	}

	pub fn (b &CudaJobBackend) read_buffer(id int, offset int, size int) ![]u8 {
		return error('compute.job.cuda: build with -d cuda to enable')
	}

	pub fn (mut b CudaJobBackend) create_buffer(size int, usage compute.BufferUsage) !int {
		_ = usage
		_ = size
		return error('compute.job.cuda: build with -d cuda to enable')
	}

	pub fn (mut b CudaJobBackend) destroy_buffer(id int) ! {
		return error('compute.job.cuda: build with -d cuda to enable')
	}

	pub fn (mut b CudaJobBackend) write_buffer(id int, offset int, data []u8) ! {
		return error('compute.job.cuda: build with -d cuda to enable')
	}

	pub fn (mut b CudaJobBackend) begin_job(meta job.JobMetadata) !int {
		return error('compute.job.cuda: build with -d cuda to enable')
	}

	pub fn (mut b CudaJobBackend) end_job(job_id int) ! {
		return error('compute.job.cuda: build with -d cuda to enable')
	}

	pub fn (mut b CudaJobBackend) launch_pass(job_id int, pass_index int,
		bindings []job.PassBinding, threads []u32) !job.JobStep {
		return error('compute.job.cuda: build with -d cuda to enable')
	}

	pub fn (mut b CudaJobBackend) close() ! {
		b.staged.close()
		b.uniforms.clear()
		b.fences.clear()
		b.ring_offsets.clear()
		return error('compute.job.cuda: build with -d cuda to enable')
	}
}
