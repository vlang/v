module vulkan

import compute
import compute.job

fn test_new_vulkan_job_backend() {
	backend := new_vulkan_job_backend() or { panic(err) }
	assert backend.name() == 'vulkan'
}

fn test_vulkan_backend_reports_capabilities() {
	backend := new_vulkan_job_backend() or { panic(err) }
	info := backend.info()
	assert info.backend == 'vulkan'
	caps := backend.job_capabilities()
	assert job.JobCapability.multi_pass in caps
	assert job.JobCapability.host_feedback in caps
}

fn test_unsupported_build_returns_requires_vulkan() {
	$if !vulkan ? {
		backend := new_vulkan_job_backend() or { panic(err) }
		meta := job.JobMetadata{
			schema_version: job.job_metadata_schema_version
			name:           't'
			buffers:        [
				job.BufferSpec{
					name:  'b'
					size:  4
					usage: compute.BufferUsage.storage
				},
			]
			passes:         [
				job.PassDesc{
					name:     'p'
					entry:    'e'
					bindings: []
					threads:  [u32(1)]
				},
			]
		}
		if _ := backend.begin_job(meta) {
			assert false, 'begin_job should fail without Vulkan'
		} else {
			assert err.msg().contains('build with -d vulkan')
		}
		if _ := backend.launch_pass(1, 0, [], [u32(1)]) {
			assert false, 'launch_pass should fail without Vulkan'
		} else {
			assert err.msg().contains('build with -d vulkan')
		}
	}
}

fn test_real_launch_requires_vulkan() {
	$if vulkan ? {
		backend := new_vulkan_job_backend() or { panic(err) }
		assert backend.name() == 'vulkan'
	}
}
