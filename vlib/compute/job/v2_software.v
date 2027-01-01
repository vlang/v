module job

import time

// SoftwareTexture is one host-memory texture owned by SoftwareJobBackendV2.
struct SoftwareTexture {
	data []u8
	spec TextureSpec
}

// SoftwareJobBackendV2 extends the host-memory v1 backend with first-class
// textures, samplers, uniform blocks and pass fences. It performs no GPU work;
// it stages resources and simulates the pass/fence protocol so v2 pipelines
// can be tested without a device.
pub struct SoftwareJobBackendV2 {
	SoftwareJobBackend
mut:
	textures     map[int]SoftwareTexture
	samplers     map[int]SamplerSpec
	uniforms     map[string][]u8
	fences       map[string]bool
	ring_offsets map[string]int
	next_texture int
	next_sampler int
	// pass_delay_ms is an optional test hook: when positive, launch_pass
	// sleeps this long on its first launch of each pass so async tests can
	// observe that run_async does not block the host thread.
	pass_delay_ms int
}

// new_software_job_backend_v2 returns an empty v2 host-memory backend.
pub fn new_software_job_backend_v2() &SoftwareJobBackendV2 {
	base := new_software_job_backend()
	return &SoftwareJobBackendV2{
		SoftwareJobBackend: *base
		textures:           map[int]SoftwareTexture{}
		samplers:           map[int]SamplerSpec{}
		uniforms:           map[string][]u8{}
		fences:             map[string]bool{}
		ring_offsets:       map[string]int{}
		next_texture:       1
		next_sampler:       1
	}
}

// create_texture allocates zeroed host memory sized from `spec`.
pub fn (mut b SoftwareJobBackendV2) create_texture(spec TextureSpec) !int {
	size := spec.byte_size()!
	id := b.next_texture
	b.next_texture++
	b.textures[id] = SoftwareTexture{
		data: []u8{len: size}
		spec: spec
	}
	return id
}

// destroy_texture releases the texture with `id`.
pub fn (mut b SoftwareJobBackendV2) destroy_texture(id int) ! {
	if id !in b.textures {
		return error('job: unknown texture id ${id}')
	}
	b.textures.delete(id)
}

fn (b &SoftwareJobBackendV2) texture_at(id int) !SoftwareTexture {
	return b.textures[id] or { return error('job: unknown texture id ${id}') }
}

// write_texture copies `data` into the texture at `offset`.
pub fn (mut b SoftwareJobBackendV2) write_texture(id int, offset int, data []u8) ! {
	mut tex := b.texture_at(id)!
	check_job_range('texture write', offset, data.len, tex.data.len)!
	copy(mut tex.data[offset..offset + data.len], data)
	b.textures[id] = tex
}

// read_texture returns a copy of the texture's packed bytes.
pub fn (b &SoftwareJobBackendV2) read_texture(id int) ![]u8 {
	tex := b.texture_at(id)!
	return tex.data.clone()
}

// create_sampler registers a sampler description and returns its id.
pub fn (mut b SoftwareJobBackendV2) create_sampler(spec SamplerSpec) !int {
	id := b.next_sampler
	b.next_sampler++
	b.samplers[id] = spec
	return id
}

// destroy_sampler releases the sampler with `id`.
pub fn (mut b SoftwareJobBackendV2) destroy_sampler(id int) ! {
	if id !in b.samplers {
		return error('job: unknown sampler id ${id}')
	}
	b.samplers.delete(id)
}

// set_uniform stores one named uniform block.
pub fn (mut b SoftwareJobBackendV2) set_uniform(name string, data []u8) ! {
	b.uniforms[name] = data.clone()
}

// begin_job_v2 validates v2 metadata and starts a job using its v1 view.
pub fn (mut b SoftwareJobBackendV2) begin_job_v2(meta JobMetadataV2) !int {
	validate_job_metadata_v2(meta)!
	return b.SoftwareJobBackend.begin_job(meta.v1_view())
}

// pre_pass runs outside the device lock so independent passes can overlap.
// When `pass_delay_ms` is positive, it sleeps before the first launch of each
// pass so async and parallel-DAG tests can observe real overlap.
pub fn (mut b SoftwareJobBackendV2) pre_pass(pass_index int) ! {
	if b.pass_delay_ms > 0 {
		key := 'parallel:${pass_index}'
		if key !in b.launched {
			b.launched[key] = true
			time.sleep(b.pass_delay_ms * time.millisecond)
		}
	}
}

// launch_pass forwards to the v1 simulation.
pub fn (mut b SoftwareJobBackendV2) launch_pass(job_id int, pass_index int,
	bindings []PassBinding, threads []u32) !JobStep {
	return b.SoftwareJobBackend.launch_pass(job_id, pass_index, bindings, threads)
}

// set_fence marks `name` as completed so dependent passes may proceed.
pub fn (mut b SoftwareJobBackendV2) set_fence(name string) ! {
	b.fences[name] = true
}

// wait_fence reports an error when a dependency fence has not completed.
pub fn (b &SoftwareJobBackendV2) wait_fence(name string) ! {
	if name !in b.fences {
		return error('job: fence ${name} is not set')
	}
}

// set_ring_offset records the active ring-buffer offset of `name` for the
// current frame so pass execution reads and writes the same slot as uploads.
pub fn (mut b SoftwareJobBackendV2) set_ring_offset(name string, offset int) ! {
	if offset < 0 {
		return error('job: ring offset for ${name} is negative: ${offset}')
	}
	b.ring_offsets[name] = offset
}

// close drops every host-memory buffer, texture, sampler, uniform and fence.
pub fn (mut b SoftwareJobBackendV2) close() ! {
	b.SoftwareJobBackend.close()!
	b.textures.clear()
	b.samplers.clear()
	b.uniforms.clear()
	b.fences.clear()
	b.ring_offsets.clear()
}
