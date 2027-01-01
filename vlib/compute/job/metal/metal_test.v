module metal

import compute
import compute.job

fn test_new_metal_job_backend() {
	backend := new_metal_job_backend() or { panic(err) }
	assert backend.name() == 'metal'
}

fn test_metal_backend_reports_capabilities() {
	backend := new_metal_job_backend() or { panic(err) }
	info := backend.info()
	assert info.backend == 'metal'
	assert compute.Capability.execute in info.capabilities
	caps := backend.job_capabilities()
	assert job.JobCapability.multi_pass in caps
	assert job.JobCapability.host_feedback in caps
}

fn test_unsupported_platform_returns_requires_metal() {
	$if !macos || !arm64 {
		backend := new_metal_job_backend() or { panic(err) }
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
			assert false, 'begin_job should fail without Metal'
		} else {
			assert err.msg().contains('requires Metal')
		}
		if _ := backend.launch_pass(1, 0, [], [u32(1)]) {
			assert false, 'launch_pass should fail without Metal'
		} else {
			assert err.msg().contains('requires Metal')
		}
	}
}

fn test_real_launch_requires_macos_arm64() {
	$if macos && arm64 {
		// Real launch tests require Metal hardware and are intentionally
		// not run in CI on this platform probe.
		backend := new_metal_job_backend() or { panic(err) }
		assert backend.name() == 'metal'
	}
}

fn test_metal_v2_resource_stubs() {
	mut backend := new_metal_job_backend() or { panic(err) }
	accept_v2_backend(backend)
	spec := job.TextureSpec{
		name:   'atlas'
		format: .rgba8_unorm
		width:  4
		height: 4
		usage:  'sampled'
	}
	id := backend.create_texture(spec)!
	backend.write_texture(id, 4, [u8(9), 8, 7, 6])!
	assert backend.read_texture(id)!.len == 64
	assert backend.read_texture(id)![4] == 9
	if _ := backend.write_texture(id, 62, [u8(1), 2, 3, 4]) {
		assert false, 'out-of-range texture write should fail'
	}
	sampler := backend.create_sampler(job.SamplerSpec{
		name:       'linear'
		filter:     .linear
		address:    .clamp_to_edge
		normalized: true
	})!
	backend.destroy_sampler(sampler)!
	backend.destroy_texture(id)!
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
