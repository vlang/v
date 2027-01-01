module vulkan

import compute.job

// begin_job_v2 validates v2 metadata and opens a backend job from its v1 view.
pub fn (mut b VulkanJobBackend) begin_job_v2(meta job.JobMetadataV2) !int {
	job.validate_job_metadata_v2(meta)!
	id := b.begin_job(meta.v1_view())!
	b.jobs_v2[id] = meta
	return id
}

// Shared v2 state tracking for both the real and stub Vulkan backend builds.
// These operations are host-side bookkeeping and work even when the Vulkan
// device is unavailable.

pub fn (mut b VulkanJobBackend) set_uniform(name string, data []u8) ! {
	b.uniforms[name] = data.clone()
}

pub fn (mut b VulkanJobBackend) set_fence(name string) ! {
	b.fences[name] = true
}

pub fn (b &VulkanJobBackend) wait_fence(name string) ! {
	if name !in b.fences {
		return error('compute.job.vulkan: fence ${name} is not set')
	}
}

pub fn (mut b VulkanJobBackend) set_ring_offset(name string, offset int) ! {
	if offset < 0 {
		return error('compute.job.vulkan: ring offset for ${name} is negative')
	}
	b.ring_offsets[name] = offset
}

pub fn (b &VulkanJobBackend) pre_pass(pass_index int) ! {
	_ = pass_index
}
