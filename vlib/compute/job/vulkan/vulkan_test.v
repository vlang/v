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

fn test_vulkan_v2_resource_stubs() {
	mut backend := new_vulkan_job_backend() or { panic(err) }
	accept_v2_backend(backend)
	spec := job.TextureSpec{
		name:   'atlas'
		format: .rgba8_unorm
		width:  4
		height: 4
		usage:  'sampled'
	}
	if _ := backend.create_texture(spec) {
		assert false, 'v2 textures should report unimplemented'
	}
	backend.set_uniform('params', [u8(1), 2])!
	backend.set_fence('stage')!
	backend.wait_fence('stage')!
	if _ := backend.wait_fence('missing') {
		assert false, 'unset fence should report an error'
	}
	backend.set_ring_offset('buffer', 8)!
}

fn accept_v2_backend(b job.JobBackendV2) {
	_ = b
}
