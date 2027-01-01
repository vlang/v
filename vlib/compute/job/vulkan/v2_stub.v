module vulkan

$if !vulkan ? {
	import compute.job

	pub fn (b &VulkanJobBackend) create_texture(spec job.TextureSpec) !int {
		_ = spec
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) destroy_texture(id int) ! {
		_ = id
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) write_texture(id int, offset int, data []u8) ! {
		_ = id
		_ = offset
		_ = data
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (b &VulkanJobBackend) read_texture(id int) ![]u8 {
		_ = id
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) create_sampler(spec job.SamplerSpec) !int {
		_ = spec
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}

	pub fn (mut b VulkanJobBackend) destroy_sampler(id int) ! {
		_ = id
		return error('compute.job.vulkan: build with -d vulkan to enable')
	}
}
