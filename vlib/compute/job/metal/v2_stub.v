module metal

import compute.job

// Texture and sampler objects are staged in host memory via StagedResourceStore
// so v2 metadata can allocate, upload and read them back on every build.
// The Metal bridge does not bind these objects to kernels yet; that requires
// extending metal.m and is deliberately left for platform-validated work.

pub fn (b &MetalJobBackend) create_texture(spec job.TextureSpec) !int {
	return b.staged.create_texture(spec)
}

pub fn (mut b MetalJobBackend) destroy_texture(id int) ! {
	return b.staged.destroy_texture(id)
}

pub fn (mut b MetalJobBackend) write_texture(id int, offset int, data []u8) ! {
	return b.staged.write_texture(id, offset, data)
}

pub fn (b &MetalJobBackend) read_texture(id int) ![]u8 {
	return b.staged.read_texture(id)
}

pub fn (mut b MetalJobBackend) create_sampler(spec job.SamplerSpec) !int {
	return b.staged.create_sampler(spec)
}

pub fn (mut b MetalJobBackend) destroy_sampler(id int) ! {
	return b.staged.destroy_sampler(id)
}
