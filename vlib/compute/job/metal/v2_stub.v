module metal

import compute.job

// Texture and sampler staging is not implemented by the Metal bridge yet.
// These entry points fail explicitly instead of silently dropping v2
// resources. Fences, uniforms and ring offsets are tracked in v2_state.v.

pub fn (b &MetalJobBackend) create_texture(spec job.TextureSpec) !int {
	_ = spec
	return error('compute.job.metal: v2 textures are not implemented')
}

pub fn (mut b MetalJobBackend) destroy_texture(id int) ! {
	_ = id
	return error('compute.job.metal: v2 textures are not implemented')
}

pub fn (mut b MetalJobBackend) write_texture(id int, offset int, data []u8) ! {
	_ = id
	_ = offset
	_ = data
	return error('compute.job.metal: v2 textures are not implemented')
}

pub fn (b &MetalJobBackend) read_texture(id int) ![]u8 {
	_ = id
	return error('compute.job.metal: v2 textures are not implemented')
}

pub fn (mut b MetalJobBackend) create_sampler(spec job.SamplerSpec) !int {
	_ = spec
	return error('compute.job.metal: v2 samplers are not implemented')
}

pub fn (mut b MetalJobBackend) destroy_sampler(id int) ! {
	_ = id
	return error('compute.job.metal: v2 samplers are not implemented')
}
