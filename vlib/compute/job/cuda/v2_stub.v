module cuda

import compute.job

// The CUDA backend satisfies job.JobBackendV2 so v2 metadata can be handed
// to it uniformly, but v2 resource staging is not implemented here yet.
// Every v2 resource call returns an explicit error instead of silently
// discarding textures, samplers, uniforms or fences.

pub fn (b &CudaJobBackend) create_texture(spec job.TextureSpec) !int {
	_ = spec
	return error('compute.job.cuda: v2 textures are not implemented')
}

pub fn (mut b CudaJobBackend) destroy_texture(id int) ! {
	_ = id
	return error('compute.job.cuda: v2 textures are not implemented')
}

pub fn (mut b CudaJobBackend) write_texture(id int, offset int, data []u8) ! {
	_ = id
	_ = offset
	_ = data
	return error('compute.job.cuda: v2 textures are not implemented')
}

pub fn (b &CudaJobBackend) read_texture(id int) ![]u8 {
	_ = id
	return error('compute.job.cuda: v2 textures are not implemented')
}

pub fn (mut b CudaJobBackend) create_sampler(spec job.SamplerSpec) !int {
	_ = spec
	return error('compute.job.cuda: v2 samplers are not implemented')
}

pub fn (mut b CudaJobBackend) destroy_sampler(id int) ! {
	_ = id
	return error('compute.job.cuda: v2 samplers are not implemented')
}

pub fn (mut b CudaJobBackend) set_uniform(name string, data []u8) ! {
	_ = name
	_ = data
	return error('compute.job.cuda: v2 uniforms are not implemented')
}

pub fn (mut b CudaJobBackend) set_fence(name string) ! {
	_ = name
	return error('compute.job.cuda: v2 fences are not implemented')
}

pub fn (b &CudaJobBackend) wait_fence(name string) ! {
	_ = name
	return error('compute.job.cuda: v2 fences are not implemented')
}

pub fn (mut b CudaJobBackend) set_ring_offset(name string, offset int) ! {
	_ = name
	_ = offset
	return error('compute.job.cuda: v2 streaming is not implemented')
}
