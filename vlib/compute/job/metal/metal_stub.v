module metal

$if !macos || !arm64 {
	import compute
	import compute.job

	// MetalJobBackend is the stub type used on platforms without Metal. Its
	// constructor succeeds so callers can probe support, but every mutating
	// operation reports that Metal on arm64 macOS is required.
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

	// new_metal_job_backend returns an empty (stub) backend.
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

	// info describes the (unavailable) Metal device.
	pub fn (b &MetalJobBackend) info() compute.DeviceInfo {
		return compute.DeviceInfo{
			name:         'metal'
			backend:      'metal'
			capabilities: [compute.Capability.execute]
		}
	}

	// job_capabilities reports the capabilities the real backend would offer.
	pub fn (b &MetalJobBackend) job_capabilities() []job.JobCapability {
		return [job.JobCapability.multi_pass, job.JobCapability.host_feedback]
	}

	pub fn (b &MetalJobBackend) read_buffer(id int, offset int, size int) ![]u8 {
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}

	pub fn (mut b MetalJobBackend) create_buffer(size int, usage compute.BufferUsage) !int {
		_ = usage
		_ = size
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}

	pub fn (mut b MetalJobBackend) destroy_buffer(id int) ! {
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}

	pub fn (mut b MetalJobBackend) write_buffer(id int, offset int, data []u8) ! {
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}

	pub fn (mut b MetalJobBackend) begin_job(meta job.JobMetadata) !int {
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}

	pub fn (mut b MetalJobBackend) end_job(job_id int) ! {
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}

	pub fn (mut b MetalJobBackend) launch_pass(job_id int, pass_index int,
		bindings []job.PassBinding, threads []u32) !job.JobStep {
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}

	pub fn (mut b MetalJobBackend) close() ! {
		b.staged.close()
		b.uniforms.clear()
		b.fences.clear()
		b.ring_offsets.clear()
		return error('compute.job.metal: requires Metal on arm64 macOS')
	}
}
