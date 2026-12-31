module vulkan

import compute.job

// The Vulkan backend satisfies job.JobBackendV2 so v2 metadata can be handed
// to it uniformly, but v2 resource staging is not implemented here yet.
// Every v2 resource call returns an explicit error instead of silently
// discarding textures, samplers, uniforms or fences.

pub fn (b &VulkanJobBackend) create_texture(spec job.TextureSpec) !int {
	_ = spec
	return error('compute.job.vulkan: v2 textures are not implemented')
}

pub fn (mut b VulkanJobBackend) destroy_texture(id int) ! {
	_ = id
	return error('compute.job.vulkan: v2 textures are not implemented')
}

pub fn (mut b VulkanJobBackend) write_texture(id int, offset int, data []u8) ! {
	_ = id
	_ = offset
	_ = data
	return error('compute.job.vulkan: v2 textures are not implemented')
}

pub fn (b &VulkanJobBackend) read_texture(id int) ![]u8 {
	_ = id
	return error('compute.job.vulkan: v2 textures are not implemented')
}

pub fn (mut b VulkanJobBackend) create_sampler(spec job.SamplerSpec) !int {
	_ = spec
	return error('compute.job.vulkan: v2 samplers are not implemented')
}

pub fn (mut b VulkanJobBackend) destroy_sampler(id int) ! {
	_ = id
	return error('compute.job.vulkan: v2 samplers are not implemented')
}

pub fn (mut b VulkanJobBackend) set_uniform(name string, data []u8) ! {
	_ = name
	_ = data
	return error('compute.job.vulkan: v2 uniforms are not implemented')
}

pub fn (mut b VulkanJobBackend) set_fence(name string) ! {
	_ = name
	return error('compute.job.vulkan: v2 fences are not implemented')
}

pub fn (b &VulkanJobBackend) wait_fence(name string) ! {
	_ = name
	return error('compute.job.vulkan: v2 fences are not implemented')
}

pub fn (mut b VulkanJobBackend) set_ring_offset(name string, offset int) ! {
	_ = name
	_ = offset
	return error('compute.job.vulkan: v2 streaming is not implemented')
}
