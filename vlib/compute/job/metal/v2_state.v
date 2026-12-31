module metal

// Shared v2 state tracking for both the real and stub Metal backend builds.
// Texture/sampler staging remains unimplemented in the Metal bridge; fences,
// uniforms, and ring offsets are tracked on the host.

pub fn (mut b MetalJobBackend) set_uniform(name string, data []u8) ! {
	b.uniforms[name] = data.clone()
}

pub fn (mut b MetalJobBackend) set_fence(name string) ! {
	b.fences[name] = true
}

pub fn (b &MetalJobBackend) wait_fence(name string) ! {
	if name !in b.fences {
		return error('compute.job.metal: fence ${name} is not set')
	}
}

pub fn (mut b MetalJobBackend) set_ring_offset(name string, offset int) ! {
	if offset < 0 {
		return error('compute.job.metal: ring offset for ${name} is negative')
	}
	b.ring_offsets[name] = offset
}

pub fn (b &MetalJobBackend) pre_pass(pass_index int) ! {
	_ = pass_index
}
