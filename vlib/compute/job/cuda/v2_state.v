module cuda

import compute.job

// begin_job_v2 validates v2 metadata, opens a v1 job view, and keeps the v2
// pass resource table for texture/sampler binding during launch_pass.
pub fn (mut b CudaJobBackend) begin_job_v2(meta job.JobMetadataV2) !int {
	job.validate_job_metadata_v2(meta)!
	id := b.begin_job(meta.v1_view())!
	b.jobs_v2[id] = meta
	return id
}

// Shared v2 state tracking for both the real and stub CUDA backend builds.
// Texture/sampler staging remains unimplemented in the CUDA bridge; fences,
// uniforms, and ring offsets are tracked on the host.

pub fn (mut b CudaJobBackend) set_uniform(name string, data []u8) ! {
	b.uniforms[name] = data.clone()
}

pub fn (mut b CudaJobBackend) set_fence(name string) ! {
	b.fences[name] = true
}

pub fn (b &CudaJobBackend) wait_fence(name string) ! {
	if name !in b.fences {
		return error('compute.job.cuda: fence ${name} is not set')
	}
}

pub fn (mut b CudaJobBackend) set_ring_offset(name string, offset int) ! {
	if offset < 0 {
		return error('compute.job.cuda: ring offset for ${name} is negative')
	}
	b.ring_offsets[name] = offset
}

pub fn (b &CudaJobBackend) pre_pass(pass_index int) ! {
	_ = pass_index
}
