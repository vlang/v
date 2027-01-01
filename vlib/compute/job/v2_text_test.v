module job

// test_glyph_atlas covers atlas packing, blit and texture/sampler descriptors.
fn test_glyph_atlas() ! {
	mut atlas := new_glyph_atlas(16, 16, 1)!
	a := atlas.insert(GlyphKey{ codepoint: 65, size: 12 }, 4, 4)!
	b := atlas.insert(GlyphKey{ codepoint: 66, size: 12 }, 4, 4)!
	assert a.x == 0 && a.y == 0
	assert b.x == 5 && b.y == 0
	repeat := atlas.insert(GlyphKey{ codepoint: 65, size: 12 }, 4, 4)!
	assert repeat == a
	assert atlas.rect(GlyphKey{ codepoint: 66, size: 12 }) or {
		assert false
		GlyphRect{}
	} == b
	mut glyph_pixels := []u8{len: 4 * 4 * 4}
	glyph_pixels[3] = 200
	atlas.blit(a, glyph_pixels)!
	assert atlas.pixels[3] == 200
	tex := atlas.texture_spec('atlas')
	assert tex.byte_size()! == 16 * 16 * 4
	sampler := atlas.sampler_spec('linear')
	assert sampler.filter == .linear
	assert sampler.address == .clamp_to_edge
	if _ := atlas.insert(GlyphKey{ codepoint: 67, size: 12 }, 100, 100) {
		assert false
	}
}

// test_template_metadata checks that the SDF generation and rasterization
// templates produce valid v2 metadata and expose textures/samplers/uniforms.
fn test_template_metadata() ! {
	atlas := new_glyph_atlas(8, 8, 0)!
	gen := sdf_generation_metadata('gen', atlas)
	validate_job_metadata_v2(gen)!
	assert gen.textures.len == 1 && gen.textures[0].name == 'atlas_sdf'
	assert gen.samplers.len == 1 && gen.uniforms.len == 1
	raster := sdf_rasterization_metadata('raster', atlas, 4, 4)
	validate_job_metadata_v2(raster)!
	assert raster.passes[1].depends_on == ['rasterize']
	assert raster.passes[0].prefetch == ['atlas_sdf']
}

// test_text_pipeline_end_to_end runs shape -> atlas lookup -> SDF rasterize ->
// composite on the host-memory backend and verifies real pixel output.
fn test_text_pipeline_end_to_end() ! {
	mut atlas := new_glyph_atlas(8, 8, 0)!
	glyph := GlyphRect{ x: 0, y: 0, width: 1, height: 1 }
	atlas.blit(glyph, [u8(255), 255, 255, 240])!
	atlas.blit(GlyphRect{ x: 1, y: 0, width: 1, height: 1 }, [u8(255), 255, 255, 200])!

	config := TextPipelineConfig{
		name:          'text'
		atlas:         atlas
		width:         4
		height:        4
		stream_frames: 2
	}
	meta := text_pipeline_metadata(config)!
	validate_job_metadata_v2(meta)!
	order := topological_pass_order(meta)!
	assert order.len == 4
	assert meta.passes[order[3]].name == 'composite'

	mut backend := new_text_software_backend(atlas, 4, 4)!
	mut device := new_job_device_v2(backend)
	mut session := device.begin_session(meta)!
	// ASCII 'A' (65) and 'B' (66) shape into glyph ids 65 and 66; the atlas
	// SDF at texel 65 % 64 == 1 has coverage 200 - 128 = 72.
	frame := FrameInput{
		buffers: {
			'text_utf8': 'AB'.bytes()
		}
		slices:  [BufferSlice{ buffer: 'glyph_bitmap', offset: 0, data: atlas.atlas_bytes() }]
	}
	fut := device.submit_frame(mut session, frame, NullResolver{})!
	result := fut.wait()!
	assert result.buffers['glyph_ids'][0] == 65
	assert result.buffers['glyph_ids'][4] == 66
	assert result.buffers['coverage'][3] == 72
	assert result.buffers['color_out'][0] == 72
	assert result.buffers['color_out'][3] == 255
	assert result.textures['color_target'].len == 4 * 4 * 4
	assert result.textures['color_target'][0] == 72

	// A second frame writes only the changed slice (ring slot 1).
	f2 := device.submit_frame(mut session, FrameInput{
		slices: [BufferSlice{ buffer: 'glyph_bitmap', offset: 0, data: atlas.atlas_bytes() }]
	}, NullResolver{})!
	r2 := f2.wait()!
	assert r2.buffers['color_out'][0] == 72
	// Each frame's shape pass wrote glyph ids into its own ring slot.
	assert r2.buffers['glyph_ids'][0] == 65
	assert r2.buffers['glyph_ids'][4 * 4 * 4] == 65
	device.end_session(mut session)!
}

// test_templates_on_software runs the public SDF generation and SDF
// rasterization templates end-to-end on the host-memory backend.
fn test_templates_on_software() ! {
	mut atlas := new_glyph_atlas(8, 8, 0)!
	atlas.blit(GlyphRect{ x: 1, y: 0, width: 1, height: 1 }, [u8(255), 255, 255, 200])!
	mut backend := new_text_software_backend(atlas, 4, 4)!
	mut device := new_job_device_v2(backend)

	gen := sdf_generation_metadata('gen', atlas)
	gen_inputs := map[string][]u8{
		'glyph_bitmap': atlas.atlas_bytes()
	}
	gen_result := device.run(gen, gen_inputs, NullResolver{})!
	assert gen_result.buffers['sdf_out'][4] == 200
	assert gen_result.textures['atlas_sdf'][4] == 200

	raster := sdf_rasterization_metadata('raster', atlas, 4, 4)
	mut glyph_ids := []u8{len: 4 * 4 * 4}
	glyph_ids[0] = 65
	raster_inputs := map[string][]u8{
		'glyph_ids': glyph_ids
		'sdf_out':   gen_result.buffers['sdf_out']
	}
	raster_result := device.run(raster, raster_inputs, NullResolver{})!
	assert raster_result.buffers['coverage'][3] == 72
	assert raster_result.buffers['color_out'][0] == 72
	assert raster_result.textures['color_target'][0] == 72
}
