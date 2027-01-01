module vulkan

$if vulkan ? {
	import compute
	import compute.job

	fn to_compute_texture_format(format job.TextureFormat) compute.TextureFormat {
		return match format {
			.rgba8_unorm { .rgba8_unorm }
			.rgba32_float { .rgba32_float }
			.r32_uint { .r32_uint }
		}
	}

	fn to_compute_sampler_desc(spec job.SamplerSpec) compute.SamplerDesc {
		filter := if spec.filter == .nearest {
			compute.SamplerFilter.nearest
		} else {
			compute.SamplerFilter.linear
		}
		address := match spec.address {
			.clamp_to_edge { compute.SamplerAddressMode.clamp_to_edge }
			.repeat { compute.SamplerAddressMode.repeat }
			.mirror_repeat { compute.SamplerAddressMode.mirror_repeat }
		}
		return compute.SamplerDesc{
			filter:  filter
			address: address
		}
	}

	// create_texture allocates a Vulkan image and stages its size in bytes.
	pub fn (mut b VulkanJobBackend) create_texture(spec job.TextureSpec) !int {
		_ := spec.byte_size()!
		tex := b.device.texture(spec.width, spec.height, to_compute_texture_format(spec.format))!
		id := b.next_texture
		b.next_texture++
		b.textures[id] = tex
		b.texture_names[spec.name] = id
		return id
	}

	// destroy_texture releases a Vulkan image created by create_texture.
	pub fn (mut b VulkanJobBackend) destroy_texture(id int) ! {
		mut tex := b.textures[id] or { return error('compute.job.vulkan: unknown texture id ${id}') }
		tex.release()!
		for name, tid in b.texture_names {
			if tid == id {
				b.texture_names.delete(name)
				break
			}
		}
		b.textures.delete(id)
	}

	// write_texture copies `data` into the image at `offset`.
	pub fn (mut b VulkanJobBackend) write_texture(id int, offset int, data []u8) ! {
		mut tex := b.textures[id] or { return error('compute.job.vulkan: unknown texture id ${id}') }
		mut bytes := tex.download()!
		check_job_range('texture write', offset, data.len, bytes.len)!
		copy(mut bytes[offset..offset + data.len], data)
		tex.upload(bytes)!
		b.textures[id] = tex
	}

	// read_texture returns the packed image bytes.
	pub fn (b &VulkanJobBackend) read_texture(id int) ![]u8 {
		tex := b.textures[id] or { return error('compute.job.vulkan: unknown texture id ${id}') }
		return tex.download()!
	}

	// create_sampler registers a Vulkan sampler description.
	pub fn (mut b VulkanJobBackend) create_sampler(spec job.SamplerSpec) !int {
		sampler := b.device.sampler(to_compute_sampler_desc(spec))!
		id := b.next_sampler
		b.next_sampler++
		b.samplers[id] = sampler
		b.sampler_names[spec.name] = id
		return id
	}

	// destroy_sampler releases a sampler created by create_sampler.
	pub fn (mut b VulkanJobBackend) destroy_sampler(id int) ! {
		mut sampler := b.samplers[id] or {
			return error('compute.job.vulkan: unknown sampler id ${id}')
		}
		sampler.release()!
		for name, sid in b.sampler_names {
			if sid == id {
				b.sampler_names.delete(name)
				break
			}
		}
		b.samplers.delete(id)
	}
}
