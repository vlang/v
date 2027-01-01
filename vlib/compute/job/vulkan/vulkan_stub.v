module vulkan

$if !vulkan ? {
	import compute
	import compute.job

	// VulkanJobBackend is the stub type used when the Vulkan backend is not
	// enabled.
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

	// new_vulkan_job_backend returns a stub backend whose constructor
	// succeeds so callers can probe support.
	pub fn new_vulkan_job_backend() !&VulkanJobBackend {
		return &VulkanJobBackend{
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

	// info describes the (unavailable) Vulkan device.
	pub fn (b &VulkanJobBackend) info() compute.DeviceInfo {
		return compute.DeviceInfo{
			name:         'vulkan'
			backend:      'vulkan'
			capabilities: [compute.Capability.execute]
		}
	}

	// job_capabilities reports the capabilities the real backend would offer.
	pub fn (b &VulkanJobBackend) job_capabilities() []job.JobCapability {
		return [job.JobCapability.multi_pass, job.JobCapability.host_feedback]
	}

	pub fn (b &VulkanJobBackend) read_buffer(id int, offset int, size int) ![]u8 {
		_ = id
		_ = offset
		_ = size
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) create_buffer(size int, usage compute.BufferUsage) !int {
		_ = size
		_ = usage
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) destroy_buffer(id int) ! {
		_ = id
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) write_buffer(id int, offset int, data []u8) ! {
		_ = id
		_ = offset
		_ = data
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) begin_job(meta job.JobMetadata) !int {
		_ = meta
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) end_job(job_id int) ! {
		_ = job_id
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) launch_pass(job_id int, pass_index int,
		bindings []job.PassBinding, threads []u32) !job.JobStep {
		_ = job_id
		_ = pass_index
		_ = bindings
		_ = threads
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) close() ! {
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}
}
