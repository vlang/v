module job

// BoundBuffer is a backend buffer plus the active ring-slot offset and the
// number of bytes available to the pass at that offset.
struct BoundBuffer {
	id     int
	offset int
	size   int
}

// TextSoftwareBackend executes the text-rendering template passes on host
// memory, so a full shape -> atlas lookup -> SDF rasterize -> composite
// pipeline can be validated end-to-end without a GPU.
pub struct TextSoftwareBackend {
	SoftwareJobBackendV2
pub mut:
	atlas         GlyphAtlas
	target_width  int
	target_height int
}

// new_text_software_backend creates a host-memory backend sized for `atlas`
// and a target framebuffer of `width` x `height`.
pub fn new_text_software_backend(atlas GlyphAtlas, width int, height int) !&TextSoftwareBackend {
	if width <= 0 || height <= 0 {
		return error('text software backend: invalid target ${width}x${height}')
	}
	base := new_software_job_backend_v2()
	return &TextSoftwareBackend{
		SoftwareJobBackendV2: *base
		atlas:                atlas
		target_width:         width
		target_height:        height
	}
}

fn (b &TextSoftwareBackend) bound_buffer(job_id int, pass_index int, bindings []PassBinding,
	name string) !BoundBuffer {
	meta := b.jobs[job_id] or { return error('text software backend: no active job ${job_id}') }
	if pass_index < 0 || pass_index >= meta.passes.len {
		return error('text software backend: invalid pass index ${pass_index}')
	}
	for i, binding in meta.passes[pass_index].bindings {
		if binding.buffer == name {
			if i >= bindings.len {
				return error('text software backend: missing binding for ${name}')
			}
			id := bindings[i].buffer_id
			offset := b.ring_offsets[name]
			capacity := b.buffer_size(id)
			if offset < 0 || offset > capacity {
				return error('text software backend: ring offset ${offset} out of range for ${name}')
			}
			size := min_int(int(binding.size), capacity - offset)
			return BoundBuffer{ id: id, offset: offset, size: size }
		}
	}
	return error('text software backend: pass ${meta.passes[pass_index].name} does not bind ${name}')
}

fn (b &TextSoftwareBackend) texture_id(name string) !int {
	for id, tex in b.textures {
		if tex.spec.name == name {
			return id
		}
	}
	return error('text software backend: unknown texture ${name}')
}

// launch_pass runs the template's CPU equivalent of each text pass, then
// reports `.done`. Other passes use the v2 simulation protocol.
pub fn (mut b TextSoftwareBackend) launch_pass(job_id int, pass_index int,
	bindings []PassBinding, threads []u32) !JobStep {
	step := b.SoftwareJobBackendV2.launch_pass(job_id, pass_index, bindings, threads)!
	if step.kind != .done {
		return step
	}
	meta := b.jobs[job_id] or { return error('job: unknown job id ${job_id}') }
	pass := meta.passes[pass_index]
	match pass.entry {
		'shape' {
			b.run_shape(job_id, pass_index, bindings)!
		}
		'atlas_lookup', 'sdf_generate' {
			b.run_atlas_lookup(job_id, pass_index, bindings)!
		}
		'sdf_rasterize' {
			b.run_sdf_rasterize(job_id, pass_index, bindings)!
		}
		'composite' {
			b.run_composite(job_id, pass_index, bindings)!
		}
		else {}
	}
	return step
}

// run_shape converts UTF-8 input text into one codepoint per target pixel
// (stored in the red channel of the glyph_ids RGBA buffer).
fn (mut b TextSoftwareBackend) run_shape(job_id int, pass_index int, bindings []PassBinding) ! {
	src := b.bound_buffer(job_id, pass_index, bindings, 'text_utf8')!
	dst := b.bound_buffer(job_id, pass_index, bindings, 'glyph_ids')!
	source := b.read_buffer(src.id, src.offset, src.size)!
	frame_bytes := min_int(b.target_width * b.target_height * 4, dst.size)
	mut glyphs := []u8{len: frame_bytes}
	mut pos := 0
	mut glyph_index := 0
	for pos < source.len && glyph_index < frame_bytes / 4 {
		cp, width := decode_utf8_char(source, pos)
		pos += width
		glyphs[glyph_index * 4] = u8(cp & 0xff)
		glyphs[glyph_index * 4 + 1] = 255
		glyphs[glyph_index * 4 + 2] = 255
		glyphs[glyph_index * 4 + 3] = 255
		glyph_index++
	}
	b.write_buffer(dst.id, dst.offset, glyphs)!
}

// run_atlas_lookup turns glyph bitmap coverage into a signed distance field
// (stored as 0..255 with 128 as the zero crossing) and stages it into the
// atlas texture.
fn (mut b TextSoftwareBackend) run_atlas_lookup(job_id int, pass_index int,
	bindings []PassBinding) ! {
	src := b.bound_buffer(job_id, pass_index, bindings, 'glyph_bitmap')!
	dst := b.bound_buffer(job_id, pass_index, bindings, 'sdf_out')!
	bitmap := b.read_buffer(src.id, src.offset, src.size)!
	mut sdf := []u8{len: bitmap.len}
	for i in 0 .. bitmap.len / 4 {
		alpha := bitmap[i * 4 + 3]
		value := if alpha >= 128 { 128 + (alpha - 128) } else { 128 - (128 - alpha) }
		sdf[i * 4] = value
		sdf[i * 4 + 1] = value
		sdf[i * 4 + 2] = value
		sdf[i * 4 + 3] = alpha
	}
	b.write_buffer(dst.id, dst.offset, sdf)!
	atlas_id := b.texture_id('atlas_sdf') or { return err }
	b.write_texture(atlas_id, 0, sdf)!
}

// run_sdf_rasterize samples the atlas SDF for each target pixel and writes
// antialiased coverage to the coverage buffer.
fn (mut b TextSoftwareBackend) run_sdf_rasterize(job_id int, pass_index int,
	bindings []PassBinding) ! {
	glyph := b.bound_buffer(job_id, pass_index, bindings, 'glyph_ids')!
	sdf_buf := b.bound_buffer(job_id, pass_index, bindings, 'sdf_out')!
	coverage_buf := b.bound_buffer(job_id, pass_index, bindings, 'coverage')!
	glyphs := b.read_buffer(glyph.id, glyph.offset, glyph.size)!
	sdf := b.read_buffer(sdf_buf.id, sdf_buf.offset, sdf_buf.size)!
	atlas_pixels := b.atlas.width * b.atlas.height
	mut coverage := []u8{len: min_int(b.target_width * b.target_height * 4, coverage_buf.size)}
	for i in 0 .. coverage.len / 4 {
		code := glyphs[i * 4]
		if code != 0 && atlas_pixels > 0 {
			texel := int(code) % atlas_pixels
			value := sdf[texel * 4]
			coverage[i * 4 + 3] = if value >= 128 { value - 128 } else { 0 }
		}
	}
	b.write_buffer(coverage_buf.id, coverage_buf.offset, coverage)!
}

// run_composite blends coverage with a white foreground onto the color
// target buffer and texture.
fn (mut b TextSoftwareBackend) run_composite(job_id int, pass_index int,
	bindings []PassBinding) ! {
	src := b.bound_buffer(job_id, pass_index, bindings, 'coverage')!
	dst := b.bound_buffer(job_id, pass_index, bindings, 'color_out')!
	coverage := b.read_buffer(src.id, src.offset, min_int(src.size, dst.size))!
	mut color := []u8{len: coverage.len}
	for i in 0 .. coverage.len / 4 {
		alpha := coverage[i * 4 + 3]
		color[i * 4] = alpha
		color[i * 4 + 1] = alpha
		color[i * 4 + 2] = alpha
		color[i * 4 + 3] = 255
	}
	b.write_buffer(dst.id, dst.offset, color)!
	target_id := b.texture_id('color_target') or { return err }
	b.write_texture(target_id, 0, color)!
}

fn (b &TextSoftwareBackend) buffer_size(id int) int {
	buf := b.buffers[id] or { return 0 }
	return buf.data.len
}

fn decode_utf8_char(data []u8, pos int) (u32, int) {
	first := data[pos]
	if first < 0x80 {
		return u32(first), 1
	}
	if first & 0xe0 == 0xc0 && pos + 1 < data.len {
		return (u32(first & 0x1f) << 6) | u32(data[pos + 1] & 0x3f), 2
	}
	if first & 0xf0 == 0xe0 && pos + 2 < data.len {
		return (u32(first & 0x0f) << 12) | (u32(data[pos + 1] & 0x3f) << 6) |
			u32(data[pos + 2] & 0x3f), 3
	}
	if first & 0xf8 == 0xf0 && pos + 3 < data.len {
		return (u32(first & 0x07) << 18) | (u32(data[pos + 1] & 0x3f) << 12) |
			(u32(data[pos + 2] & 0x3f) << 6) | u32(data[pos + 3] & 0x3f), 4
	}
	return u32(first), 1
}

fn min_int(a int, b int) int {
	if a < b {
		return a
	}
	return b
}
