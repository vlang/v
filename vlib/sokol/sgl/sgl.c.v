module sgl

import sokol.gfx
import sokol.memory

pub const version = gfx.version + 1

pub const context = Context{0x00010001} // C.SGL_DEFAULT_CONTEXT = { 0x00010001 }

// setup/shutdown/misc
@[unsafe]
pub fn setup(desc &Desc) {
	if desc.allocator.alloc_fn == unsafe { nil } && desc.allocator.free_fn == unsafe { nil } {
		unsafe {
			desc.allocator.alloc_fn = memory.salloc
			desc.allocator.free_fn = memory.sfree
			desc.allocator.user_data = voidptr(0x10000561)
		}
	}
	if desc.logger.func == unsafe { nil } {
		unsafe {
			desc.logger.func = memory.slog
		}
	}
	C.sgl_setup(desc)
}

// shutdown releases all sokol_gl resources.
pub fn shutdown() {
	C.sgl_shutdown()
}

// error returns the last error of the default context as an SglError.
@[inline]
pub fn error() SglError {
	return unsafe { SglError(int(C.sgl_error())) }
}

// context_error returns the last error of ctx as an SglError.
@[inline]
pub fn context_error(ctx Context) SglError {
	return unsafe { SglError(int(C.sgl_context_error(ctx))) }
}

// rad converts degrees to radians.
@[inline]
pub fn rad(deg f32) f32 {
	return C.sgl_rad(deg)
}

// deg converts radians to degrees.
@[inline]
pub fn deg(rad f32) f32 {
	return C.sgl_deg(rad)
}

// context functions
@[inline]
pub fn make_context(desc &ContextDesc) Context {
	return C.sgl_make_context(desc)
}

// destroy_context releases a context created with make_context.
@[inline]
pub fn destroy_context(ctx Context) {
	C.sgl_destroy_context(ctx)
}

// set_context makes ctx the current context.
@[inline]
pub fn set_context(ctx Context) {
	C.sgl_set_context(ctx)
}

// get_context returns the current context.
@[inline]
pub fn get_context() Context {
	return C.sgl_get_context()
}

// default_context returns the built-in context.
@[inline]
pub fn default_context() Context {
	return C.sgl_default_context()
}

// create and destroy pipeline objects
@[inline]
pub fn make_pipeline(desc &gfx.PipelineDesc) Pipeline {
	return C.sgl_make_pipeline(desc)
}

// context_make_pipeline creates a pipeline for ctx from a sokol_gfx pipeline descriptor.
@[inline]
pub fn context_make_pipeline(ctx Context, desc &gfx.PipelineDesc) Pipeline {
	return C.sgl_context_make_pipeline(ctx, desc)
}

// destroy_pipeline releases a pipeline created by sgl.
@[inline]
pub fn destroy_pipeline(pip Pipeline) {
	C.sgl_destroy_pipeline(pip)
}

// render state functions
@[inline]
pub fn defaults() {
	C.sgl_defaults()
}

// viewport sets the viewport rectangle.
@[inline]
pub fn viewport(x int, y int, w int, h int, origin_top_left bool) {
	C.sgl_viewport(x, y, w, h, origin_top_left)
}

// scissor_rect sets the scissor rectangle in integer pixels.
@[inline]
pub fn scissor_rect(x int, y int, w int, h int, origin_top_left bool) {
	C.sgl_scissor_rect(x, y, w, h, origin_top_left)
}

// scissor_rectf sets the scissor rectangle in float pixels.
@[inline]
pub fn scissor_rectf(x f32, y f32, w f32, h f32, origin_top_left bool) {
	C.sgl_scissor_rectf(x, y, w, h, origin_top_left)
}

// enable_texture enables textured drawing in the current context.
@[inline]
pub fn enable_texture() {
	C.sgl_enable_texture()
}

// disable_texture disables textured drawing.
@[inline]
pub fn disable_texture() {
	C.sgl_disable_texture()
}

// texture binds a sokol_gfx image and sampler for subsequent draws.
@[inline]
pub fn texture(img gfx.Image, smp gfx.Sampler) {
	C.sgl_texture(img, smp)
}

// pipeline stack functions
@[inline]
pub fn load_default_pipeline() {
	C.sgl_load_default_pipeline()
}

// default_pipeline loads the default pipeline (same as load_default_pipeline).
@[inline]
pub fn default_pipeline() {
	C.sgl_load_default_pipeline()
}

// load_pipeline makes pip the current pipeline.
@[inline]
pub fn load_pipeline(pip Pipeline) {
	C.sgl_load_pipeline(pip)
}

// push_pipeline saves the current pipeline on the stack.
@[inline]
pub fn push_pipeline() {
	C.sgl_push_pipeline()
}

// pop_pipeline restores the pipeline saved by push_pipeline.
@[inline]
pub fn pop_pipeline() {
	C.sgl_pop_pipeline()
}

// matrix stack functions
@[inline]
pub fn matrix_mode_modelview() {
	C.sgl_matrix_mode_modelview()
}

// matrix_mode_projection switches subsequent matrix operations to the projection matrix.
@[inline]
pub fn matrix_mode_projection() {
	C.sgl_matrix_mode_projection()
}

// matrix_mode_texture switches subsequent matrix operations to the texture matrix.
@[inline]
pub fn matrix_mode_texture() {
	C.sgl_matrix_mode_texture()
}

// load_identity replaces the current matrix with the identity matrix.
@[inline]
pub fn load_identity() {
	C.sgl_load_identity()
}

// load_matrix replaces the current matrix with m (16 floats, column-major).
@[inline]
pub fn load_matrix(m []f32) {
	C.sgl_load_matrix(m.data)
}

// load_transpose_matrix replaces the current matrix with the transpose of m.
@[inline]
pub fn load_transpose_matrix(m []f32) {
	C.sgl_load_transpose_matrix(m.data)
}

// mult_matrix multiplies the current matrix by m.
@[inline]
pub fn mult_matrix(m []f32) {
	C.sgl_mult_matrix(m.data)
}

// mult_transpose_matrix multiplies the current matrix by the transpose of m.
@[inline]
pub fn mult_transpose_matrix(m []f32) {
	C.sgl_mult_transpose_matrix(m.data)
}

// rotate multiplies the current matrix by a rotation of angle_rad around (x, y, z).
@[inline]
pub fn rotate(angle_rad f32, x f32, y f32, z f32) {
	C.sgl_rotate(angle_rad, x, y, z)
}

// scale multiplies the current matrix by a scaling matrix.
@[inline]
pub fn scale(x f32, y f32, z f32) {
	C.sgl_scale(x, y, z)
}

// translate multiplies the current matrix by a translation matrix.
@[inline]
pub fn translate(x f32, y f32, z f32) {
	C.sgl_translate(x, y, z)
}

// frustum multiplies the current matrix by a perspective frustum.
@[inline]
pub fn frustum(l f32, r f32, b f32, t f32, n f32, f f32) {
	C.sgl_frustum(l, r, b, t, n, f)
}

// ortho multiplies the current matrix by an orthographic projection.
@[inline]
pub fn ortho(l f32, r f32, b f32, t f32, n f32, f f32) {
	C.sgl_ortho(l, r, b, t, n, f)
}

// perspective multiplies the current matrix by a perspective projection.
@[inline]
pub fn perspective(fov_y f32, aspect f32, z_near f32, z_far f32) {
	C.sgl_perspective(fov_y, aspect, z_near, z_far)
}

// lookat multiplies the current matrix by a view matrix looking from eye to center with the given up vector.
@[inline]
pub fn lookat(eye_x f32, eye_y f32, eye_z f32, center_x f32, center_y f32, center_z f32, up_x f32, up_y f32,
	up_z f32) {
	C.sgl_lookat(eye_x, eye_y, eye_z, center_x, center_y, center_z, up_x, up_y, up_z)
}

// push_matrix saves the current matrix on the stack.
@[inline]
pub fn push_matrix() {
	C.sgl_push_matrix()
}

// pop_matrix restores the matrix saved by push_matrix.
@[inline]
pub fn pop_matrix() {
	C.sgl_pop_matrix()
}

// these functions only set the internal 'current texcoord / color' (valid inside or outside begin/end)
@[inline]
pub fn t2f(u f32, v f32) {
	C.sgl_t2f(u, v)
}

// c3f sets the current color from RGB floats (0.0..1.0).
@[inline]
pub fn c3f(r f32, g f32, b f32) {
	C.sgl_c3f(r, g, b)
}

// c4f sets the current color from RGBA floats (0.0..1.0).
@[inline]
pub fn c4f(r f32, g f32, b f32, a f32) {
	C.sgl_c4f(r, g, b, a)
}

// c3b sets the current color from RGB bytes (0..255).
@[inline]
pub fn c3b(r u8, g u8, b u8) {
	C.sgl_c3b(r, g, b)
}

// c4b sets the current color from RGBA bytes (0..255).
@[inline]
pub fn c4b(r u8, g u8, b u8, a u8) {
	C.sgl_c4b(r, g, b, a)
}

// c1i sets the current color from a packed 32-bit RGBA value.
@[inline]
pub fn c1i(rgba u32) {
	C.sgl_c1i(rgba)
}

// point_size sets the size of points in pixels.
@[inline]
pub fn point_size(s f32) {
	C.sgl_point_size(s)
}

// define primitives, each begin/end is one draw command
@[inline]
pub fn begin_points() {
	C.sgl_begin_points()
}

// begin_lines starts a list of independent line segments.
@[inline]
pub fn begin_lines() {
	C.sgl_begin_lines()
}

// begin_line_strip starts a connected line strip.
@[inline]
pub fn begin_line_strip() {
	C.sgl_begin_line_strip()
}

// begin_triangles starts a list of independent triangles.
@[inline]
pub fn begin_triangles() {
	C.sgl_begin_triangles()
}

// begin_triangle_strip starts a connected triangle strip.
@[inline]
pub fn begin_triangle_strip() {
	C.sgl_begin_triangle_strip()
}

// begin_quads starts a list of quads.
@[inline]
pub fn begin_quads() {
	C.sgl_begin_quads()
}

// v2f emits a 2D vertex.
@[inline]
pub fn v2f(x f32, y f32) {
	C.sgl_v2f(x, y)
}

// v3f emits a 3D vertex.
@[inline]
pub fn v3f(x f32, y f32, z f32) {
	C.sgl_v3f(x, y, z)
}

// v2f_t2f emits a 2D vertex with texture coordinates.
@[inline]
pub fn v2f_t2f(x f32, y f32, u f32, v f32) {
	C.sgl_v2f_t2f(x, y, u, v)
}

// v3f_t2f emits a 3D vertex with texture coordinates.
@[inline]
pub fn v3f_t2f(x f32, y f32, z f32, u f32, v f32) {
	C.sgl_v3f_t2f(x, y, z, u, v)
}

// v2f_c3f emits a 2D vertex with an RGB float color.
@[inline]
pub fn v2f_c3f(x f32, y f32, r f32, g f32, b f32) {
	C.sgl_v2f_c3f(x, y, r, g, b)
}

// v2f_c3b emits a 2D vertex with an RGB byte color.
@[inline]
pub fn v2f_c3b(x f32, y f32, r u8, g u8, b u8) {
	C.sgl_v2f_c3b(x, y, r, g, b)
}

// v2f_c4f emits a 2D vertex with an RGBA float color.
@[inline]
pub fn v2f_c4f(x f32, y f32, r f32, g f32, b f32, a f32) {
	C.sgl_v2f_c4f(x, y, r, g, b, a)
}

// v2f_c4b emits a 2D vertex with an RGBA byte color.
@[inline]
pub fn v2f_c4b(x f32, y f32, r u8, g u8, b u8, a u8) {
	C.sgl_v2f_c4b(x, y, r, g, b, a)
}

// v2f_c1i emits a 2D vertex with a packed RGBA color.
@[inline]
pub fn v2f_c1i(x f32, y f32, rgba u32) {
	C.sgl_v2f_c1i(x, y, rgba)
}

// v3f_c3f emits a 3D vertex with an RGB float color.
@[inline]
pub fn v3f_c3f(x f32, y f32, z f32, r f32, g f32, b f32) {
	C.sgl_v3f_c3f(x, y, z, r, g, b)
}

// v3f_c3b emits a 3D vertex with an RGB byte color.
@[inline]
pub fn v3f_c3b(x f32, y f32, z f32, r u8, g u8, b u8) {
	C.sgl_v3f_c3b(x, y, z, r, g, b)
}

// v3f_c4f emits a 3D vertex with an RGBA float color.
@[inline]
pub fn v3f_c4f(x f32, y f32, z f32, r f32, g f32, b f32, a f32) {
	C.sgl_v3f_c4f(x, y, z, r, g, b, a)
}

// v3f_c4b emits a 3D vertex with an RGBA byte color.
@[inline]
pub fn v3f_c4b(x f32, y f32, z f32, r u8, g u8, b u8, a u8) {
	C.sgl_v3f_c4b(x, y, z, r, g, b, a)
}

// v3f_c1i emits a 3D vertex with a packed RGBA color.
@[inline]
pub fn v3f_c1i(x f32, y f32, z f32, rgba u32) {
	C.sgl_v3f_c1i(x, y, z, rgba)
}

// v2f_t2f_c3f emits a textured 2D vertex with an RGB float color.
@[inline]
pub fn v2f_t2f_c3f(x f32, y f32, u f32, v f32, r f32, g f32, b f32) {
	C.sgl_v2f_t2f_c3f(x, y, u, v, r, g, b)
}

// v2f_t2f_c3b emits a textured 2D vertex with an RGB byte color.
@[inline]
pub fn v2f_t2f_c3b(x f32, y f32, u f32, v f32, r u8, g u8, b u8) {
	C.sgl_v2f_t2f_c3b(x, y, u, v, r, g, b)
}

// v2f_t2f_c4f emits a textured 2D vertex with an RGBA float color.
@[inline]
pub fn v2f_t2f_c4f(x f32, y f32, u f32, v f32, r f32, g f32, b f32, a f32) {
	C.sgl_v2f_t2f_c4f(x, y, u, v, r, g, b, a)
}

// v2f_t2f_c4b emits a textured 2D vertex with an RGBA byte color.
@[inline]
pub fn v2f_t2f_c4b(x f32, y f32, u f32, v f32, r u8, g u8, b u8, a u8) {
	C.sgl_v2f_t2f_c4b(x, y, u, v, r, g, b, a)
}

// v2f_t2f_c1i emits a textured 2D vertex with a packed RGBA color.
@[inline]
pub fn v2f_t2f_c1i(x f32, y f32, u f32, v f32, rgba u32) {
	C.sgl_v2f_t2f_c1i(x, y, u, v, rgba)
}

// v3f_t2f_c3f emits a textured 3D vertex with an RGB float color.
@[inline]
pub fn v3f_t2f_c3f(x f32, y f32, z f32, u f32, v f32, r f32, g f32, b f32) {
	C.sgl_v3f_t2f_c3f(x, y, z, u, v, r, g, b)
}

// v3f_t2f_c3b emits a textured 3D vertex with an RGB byte color.
@[inline]
pub fn v3f_t2f_c3b(x f32, y f32, z f32, u f32, v f32, r u8, g u8, b u8) {
	C.sgl_v3f_t2f_c3b(x, y, z, u, v, r, g, b)
}

// v3f_t2f_c4f emits a textured 3D vertex with an RGBA float color.
@[inline]
pub fn v3f_t2f_c4f(x f32, y f32, z f32, u f32, v f32, r f32, g f32, b f32, a f32) {
	C.sgl_v3f_t2f_c4f(x, y, z, u, v, r, g, b, a)
}

// v3f_t2f_c4b emits a textured 3D vertex with an RGBA byte color.
@[inline]
pub fn v3f_t2f_c4b(x f32, y f32, z f32, u f32, v f32, r u8, g u8, b u8, a u8) {
	C.sgl_v3f_t2f_c4b(x, y, z, u, v, r, g, b, a)
}

// v3f_t2f_c1i emits a textured 3D vertex with a packed RGBA color.
@[inline]
pub fn v3f_t2f_c1i(x f32, y f32, z f32, u f32, v f32, rgba u32) {
	C.sgl_v3f_t2f_c1i(x, y, z, u, v, rgba)
}

// end finishes the current primitive.
@[inline]
pub fn end() {
	C.sgl_end()
}

// render recorded commands
@[inline]
pub fn draw() {
	C.sgl_draw()
}

// context_draw draws the geometry recorded in ctx.
@[inline]
pub fn context_draw(ctx Context) {
	C.sgl_context_draw(ctx)
}
