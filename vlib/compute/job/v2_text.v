module job

// GlyphKey identifies one glyph in a font atlas.
pub struct GlyphKey {
pub mut:
	codepoint u32
	size      int
}

// GlyphRect is the packed position of a glyph inside an atlas.
pub struct GlyphRect {
pub mut:
	x      int
	y      int
	width  int
	height int
}

// GlyphAtlas packs glyph bitmaps into a GPU-resident texture using a
// shelf/row allocator. The CPU owns shaping and layout; the atlas bytes are
// staged to the GPU through the job's texture resources.
pub struct GlyphAtlas {
pub mut:
	width      int
	height     int
	padding    int
	cursor_x   int
	cursor_y   int
	row_height int
	entries    map[string]GlyphRect
	pixels     []u8
}

pub fn glyph_key_id(key GlyphKey) string {
	return '${key.codepoint}:${key.size}'
}

// new_glyph_atlas creates an empty RGBA8 atlas of `width` x `height` texels.
pub fn new_glyph_atlas(width int, height int, padding int) !GlyphAtlas {
	if width <= 0 || height <= 0 || padding < 0 {
		return error('glyph atlas: invalid dimensions ${width}x${height} padding ${padding}')
	}
	return GlyphAtlas{
		width:   width
		height:  height
		padding: padding
		entries: map[string]GlyphRect{}
		pixels:  []u8{len: width * height * 4}
	}
}

// insert reserves a `w` x `h` rectangle for `key`, growing a new shelf when
// the current row cannot fit it. It returns an error when the atlas is full.
pub fn (mut a GlyphAtlas) insert(key GlyphKey, w int, h int) !GlyphRect {
	id := glyph_key_id(key)
	if id in a.entries {
		return a.entries[id]
	}
	if w <= 0 || h <= 0 || w > a.width || h > a.height {
		return error('glyph atlas: glyph ${w}x${h} does not fit ${a.width}x${a.height}')
	}
	pad := a.padding
	if a.cursor_x + w + pad > a.width {
		a.cursor_x = pad
		a.cursor_y += a.row_height + pad
		a.row_height = 0
	}
	if a.cursor_y + h + pad > a.height {
		return error('glyph atlas: out of space for glyph ${key.codepoint} (${w}x${h})')
	}
	rect := GlyphRect{
		x:      a.cursor_x
		y:      a.cursor_y
		width:  w
		height: h
	}
	a.entries[id] = rect
	a.cursor_x += w + pad
	if h > a.row_height {
		a.row_height = h
	}
	return rect
}

// rect returns the packed rectangle previously assigned to `key`.
pub fn (a GlyphAtlas) rect(key GlyphKey) ?GlyphRect {
	return a.entries[glyph_key_id(key)] or { return none }
}

// blit copies RGBA `data` (`w` x `h`) into the atlas at `rect`.
pub fn (mut a GlyphAtlas) blit(rect GlyphRect, data []u8) ! {
	if rect.x < 0 || rect.y < 0 || rect.x + rect.width > a.width || rect.y + rect.height > a.height {
		return error('glyph atlas: blit rectangle outside atlas')
	}
	if data.len != rect.width * rect.height * 4 {
		return error('glyph atlas: blit expects ${rect.width * rect.height * 4} bytes, got ${data.len}')
	}
	for row in 0 .. rect.height {
		dst := ((rect.y + row) * a.width + rect.x) * 4
		src := row * rect.width * 4
		copy(mut a.pixels[dst..dst + rect.width * 4], data[src..src + rect.width * 4])
	}
}

// texture_spec returns the RGBA8 texture descriptor for this atlas.
pub fn (a GlyphAtlas) texture_spec(name string) TextureSpec {
	return TextureSpec{
		name:   name
		format: .rgba8_unorm
		width:  a.width
		height: a.height
		usage:  'sampled'
	}
}

// sampler_spec returns a linear, edge-clamped sampler for SDF filtering.
pub fn (a GlyphAtlas) sampler_spec(name string) SamplerSpec {
	return SamplerSpec{
		name:       name
		filter:     .linear
		address:    .clamp_to_edge
		normalized: true
	}
}

// atlas_bytes returns a copy of the atlas texels ready for GPU upload.
pub fn (a GlyphAtlas) atlas_bytes() []u8 {
	return a.pixels.clone()
}

// sdf_generation_metadata returns the SDF generation half of the text
// pipeline: glyph bitmap -> signed distance field -> GPU atlas texture.
pub fn sdf_generation_metadata(name string, atlas GlyphAtlas) JobMetadataV2 {
	atlas_size := atlas.width * atlas.height
	return JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           name
		buffers:        [
			BufferSpec{ name: 'glyph_bitmap', size: u64(atlas_size * 4), usage: .storage },
			BufferSpec{ name: 'sdf_out', size: u64(atlas_size * 4), usage: .storage },
		]
		textures:       [TextureSpec{
			name:   'atlas_sdf'
			format: .rgba8_unorm
			width:  atlas.width
			height: atlas.height
			usage:  'storage'
		}]
		samplers:       [atlas.sampler_spec('atlas_sampler')]
		uniforms:       [UniformSpec{ name: 'sdf_params', size: 16 }]
		passes:         [PassDescV2{
			name:      'sdf_generate'
			entry:     'sdf_generate'
			bindings:  [
				BindingDesc{ buffer: 'glyph_bitmap', offset: 0, size: u64(atlas_size * 4), access: 'read' },
				BindingDesc{ buffer: 'sdf_out', offset: 0, size: u64(atlas_size * 4), access: 'write' },
			]
			resources: [
				ResourceBinding{ name: 'atlas_sdf', kind: .texture, index: 0 },
				ResourceBinding{ name: 'atlas_sampler', kind: .sampler, index: 1 },
				ResourceBinding{ name: 'sdf_params', kind: .uniform, index: 2 },
			]
			threads:   [
				u32(atlas.width),
				u32(atlas.height),
				1,
			]
		}]
	}
}

// sdf_rasterization_metadata returns the rasterization half of the text
// pipeline: atlas lookup -> SDF rasterization -> color composition.
pub fn sdf_rasterization_metadata(name string, atlas GlyphAtlas, width int,
	height int) JobMetadataV2 {
	pixels := width * height * 4
	return JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           name
		buffers:        [
			BufferSpec{ name: 'sdf_out', size: u64(atlas.width * atlas.height * 4), usage: .storage },
			BufferSpec{ name: 'glyph_ids', size: u64(pixels), usage: .storage },
			BufferSpec{ name: 'coverage', size: u64(pixels), usage: .storage },
			BufferSpec{ name: 'color_out', size: u64(pixels), usage: .storage },
		]
		textures:       [atlas.texture_spec('atlas_sdf'), TextureSpec{
			name:   'color_target'
			format: .rgba8_unorm
			width:  width
			height: height
			usage:  'render_target'
		}]
		samplers:       [atlas.sampler_spec('atlas_sampler')]
		uniforms:       [UniformSpec{ name: 'raster_params', size: 16 }]
		passes:         [
			PassDescV2{
				name:      'rasterize'
				entry:     'sdf_rasterize'
				bindings:  [
					BindingDesc{ buffer: 'glyph_ids', offset: 0, size: u64(pixels), access: 'read' },
					BindingDesc{ buffer: 'sdf_out', offset: 0, size: u64(atlas.width * atlas.height * 4), access: 'read' },
					BindingDesc{ buffer: 'coverage', offset: 0, size: u64(pixels), access: 'write' },
				]
				resources: [
					ResourceBinding{ name: 'atlas_sdf', kind: .texture, index: 0 },
					ResourceBinding{ name: 'atlas_sampler', kind: .sampler, index: 1 },
					ResourceBinding{ name: 'raster_params', kind: .uniform, index: 2 },
				]
				threads:   [
					u32(width),
					u32(height),
					1,
				]
				prefetch:  ['atlas_sdf']
			},
			PassDescV2{
				name:       'composite'
				entry:      'composite'
				bindings:   [
					BindingDesc{ buffer: 'coverage', offset: 0, size: u64(pixels), access: 'read' },
					BindingDesc{ buffer: 'color_out', offset: 0, size: u64(pixels), access: 'write' },
				]
				resources:  [ResourceBinding{ name: 'color_target', kind: .texture, index: 0 }]
				threads:    [
					u32(width),
					u32(height),
					1,
				]
				depends_on: ['rasterize']
			},
		]
	}
}

// TextPipelineConfig describes the dimensions and streaming options of a
// complete CPU (shaping/layout) -> GPU (rasterization/composition) pipeline.
pub struct TextPipelineConfig {
pub mut:
	name          string
	atlas         GlyphAtlas
	width         int
	height        int
	stream_frames int
}

// text_pipeline_metadata composes shape -> atlas lookup -> SDF rasterize ->
// composite into one job with an explicit pass dependency graph and shared
// atlas texture/sampler resources.
pub fn text_pipeline_metadata(config TextPipelineConfig) !JobMetadataV2 {
	if config.width <= 0 || config.height <= 0 {
		return error('text pipeline: invalid target ${config.width}x${config.height}')
	}
	if config.name == '' {
		return error('text pipeline: name is empty')
	}
	atlas_size := config.atlas.width * config.atlas.height * 4
	pixels := config.width * config.height * 4
	mut streams := []StreamSpec{}
	if config.stream_frames > 1 {
		streams << StreamSpec{
			buffer:          'glyph_ids'
			ring_slots:      config.stream_frames
			stride:          pixels
			partial_updates: true
			dynamic:         true
		}
	}
	return JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           config.name
		buffers:        [
			BufferSpec{ name: 'text_utf8', size: u64(atlas_size), usage: .storage },
			BufferSpec{ name: 'glyph_bitmap', size: u64(atlas_size), usage: .storage },
			BufferSpec{ name: 'sdf_out', size: u64(atlas_size), usage: .storage },
			BufferSpec{ name: 'glyph_ids', size: u64(pixels * config.max_stream_slots()), usage: .storage },
			BufferSpec{ name: 'coverage', size: u64(pixels), usage: .storage },
			BufferSpec{ name: 'color_out', size: u64(pixels), usage: .storage },
		]
		textures:       [
			config.atlas.texture_spec('atlas_sdf'),
			TextureSpec{
				name:   'color_target'
				format: .rgba8_unorm
				width:  config.width
				height: config.height
				usage:  'render_target'
			},
		]
		samplers:       [config.atlas.sampler_spec('atlas_sampler')]
		uniforms:       [
			UniformSpec{ name: 'sdf_params', size: 16 },
			UniformSpec{ name: 'raster_params', size: 16 },
		]
		streams:        streams
		passes:         [
			PassDescV2{
				name:     'shape'
				entry:    'shape'
				bindings: [
					BindingDesc{ buffer: 'text_utf8', offset: 0, size: u64(atlas_size), access: 'read' },
					BindingDesc{ buffer: 'glyph_ids', offset: 0, size: u64(pixels), access: 'write' },
				]
				threads:  [
					u32(config.width),
					u32(config.height),
					1,
				]
				priority: 3
				prefetch: ['atlas_sdf']
			},
			PassDescV2{
				name:       'atlas_lookup'
				entry:      'atlas_lookup'
				bindings:   [
					BindingDesc{ buffer: 'glyph_bitmap', offset: 0, size: u64(atlas_size), access: 'read' },
					BindingDesc{ buffer: 'sdf_out', offset: 0, size: u64(atlas_size), access: 'write' },
				]
				resources:  [
					ResourceBinding{ name: 'atlas_sdf', kind: .texture, index: 0 },
					ResourceBinding{ name: 'atlas_sampler', kind: .sampler, index: 1 },
				]
				threads:    [
					u32(config.atlas.width),
					u32(config.atlas.height),
					1,
				]
				depends_on: ['shape']
				priority:   2
			},
			PassDescV2{
				name:       'sdf_rasterize'
				entry:      'sdf_rasterize'
				bindings:   [
					BindingDesc{ buffer: 'glyph_ids', offset: 0, size: u64(pixels), access: 'read' },
					BindingDesc{ buffer: 'sdf_out', offset: 0, size: u64(atlas_size), access: 'read' },
					BindingDesc{ buffer: 'coverage', offset: 0, size: u64(pixels), access: 'write' },
				]
				resources:  [
					ResourceBinding{ name: 'atlas_sdf', kind: .texture, index: 0 },
					ResourceBinding{ name: 'atlas_sampler', kind: .sampler, index: 1 },
					ResourceBinding{ name: 'raster_params', kind: .uniform, index: 2 },
				]
				threads:    [
					u32(config.width),
					u32(config.height),
					1,
				]
				depends_on: ['atlas_lookup']
				priority:   1
			},
			PassDescV2{
				name:       'composite'
				entry:      'composite'
				bindings:   [
					BindingDesc{ buffer: 'coverage', offset: 0, size: u64(pixels), access: 'read' },
					BindingDesc{ buffer: 'color_out', offset: 0, size: u64(pixels), access: 'write' },
				]
				resources:  [ResourceBinding{ name: 'color_target', kind: .texture, index: 0 }]
				threads:    [
					u32(config.width),
					u32(config.height),
					1,
				]
				depends_on: ['sdf_rasterize']
			},
		]
	}
}

fn (c TextPipelineConfig) max_stream_slots() int {
	if c.stream_frames > 1 {
		return c.stream_frames
	}
	return 1
}
