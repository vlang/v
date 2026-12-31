module cuda

import compute.job

// Texture and sampler staging is not implemented by the CUDA driver bridge
// yet. These entry points fail explicitly instead of silently dropping v2
// resources. Fences, uniforms and ring offsets are tracked in v2_state.v.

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
