module canvas

import sokol.gfx

// draw_float_alpha_mask_texture shades the R32Float coverage of a Metal texture with the
// paint's color. Metal samples the R32Float coverage as (r, r, r, r). Sokol keeps the
// borrowed texture alive through the queued draw and surface readback.
pub fn (mut s GpuSurface) draw_float_alpha_mask_texture(texture voidptr, width int, height int, paint Paint) ! {
	if texture == unsafe { nil } || width <= 0 || height <= 0 || width > 4096
		|| height > 4096 || width * height > 4 * 1024 * 1024 {
		return error('gg.canvas: invalid floating alpha mask texture')
	}
	if s.layer != unsafe { nil } {
		mut top := s.layer
		top.draw_float_alpha_mask_texture(texture, width, height, paint)!
		return
	}
	mut desc := gfx.ImageDesc{
		width:        width
		height:       height
		pixel_format: .r32f
	}
	desc.mtl_textures[0] = texture
	image := gfx.make_image(&desc)
	if gfx.query_image_state(image) != .valid {
		gfx.destroy_image(image)
		return error('gg.canvas: failed to wrap floating alpha mask texture')
	}
	s.retired << &GpuSurface{ ctx: s.ctx, color: image }
	s.draw_shape(ShapeGeometry{
		kind: .rect
		rect: Rect.ltrb(0, 0, f32(width), f32(height))
	}, Paint{
		anti_alias:  paint.anti_alias
		layer_image: LayerImage{
			image:          image
			texture_width:  width
			texture_height: height
			mask_color:     paint.color.premul()
		}
	})!
}
