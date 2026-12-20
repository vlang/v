module gfx

import sokol.c as _
import sokol.memory

pub const version = 1

// setup initialises the SOKOL's gfx library, based on the information passed in `desc`
@[unsafe]
pub fn setup(desc &Desc) {
	if desc.allocator.alloc_fn == unsafe { nil } && desc.allocator.free_fn == unsafe { nil } {
		unsafe {
			desc.allocator.alloc_fn = memory.salloc
			desc.allocator.free_fn = memory.sfree
			desc.allocator.user_data = voidptr(0x1006fec5)
		}
	}
	if desc.logger.func == unsafe { nil } {
		unsafe {
			desc.logger.func = memory.slog
		}
	}
	C.sg_setup(desc)
}

// shutdown tells the SOKOL's gfx library to shutdown, and release the resources it is using
pub fn shutdown() {
	C.sg_shutdown()
}

// is_valid reports whether sokol_gfx was initialized successfully.
@[inline]
pub fn is_valid() bool {
	return C.sg_isvalid()
}

@[inline]
fn ensure_initialized(op string) {
	if is_valid() {
		return
	}
	panic('sokol.gfx is not initialized; call gfx.setup(...) before ${op}')
}

// reset_state_cache invalidates the cached render state, for example after external graphics calls changed it.
@[inline]
pub fn reset_state_cache() {
	C.sg_reset_state_cache()
}

// resource creation, destruction and updating
// make_buffer creates a GPU buffer.
// make_buffer requires `gfx.setup(...)` to have completed first.
@[inline]
pub fn make_buffer(desc &BufferDesc) Buffer {
	ensure_initialized('gfx.make_buffer(...)')
	return C.sg_make_buffer(desc)
}

// make_image creates a GPU image.
// make_image requires `gfx.setup(...)` to have completed first.
@[inline]
pub fn make_image(desc &ImageDesc) Image {
	ensure_initialized('gfx.make_image(...)')
	return C.sg_make_image(desc)
}

// make_sampler creates a GPU sampler.
// make_sampler requires `gfx.setup(...)` to have completed first.
@[inline]
pub fn make_sampler(desc &SamplerDesc) Sampler {
	ensure_initialized('gfx.make_sampler(...)')
	return C.sg_make_sampler(desc)
}

// make_shader creates a GPU shader.
// make_shader requires `gfx.setup(...)` to have completed first.
@[inline]
pub fn make_shader(desc &ShaderDesc) Shader {
	ensure_initialized('gfx.make_shader(...)')
	return C.sg_make_shader(desc)
}

// make_pipeline creates a GPU pipeline.
// make_pipeline requires `gfx.setup(...)` to have completed first.
@[inline]
pub fn make_pipeline(desc &PipelineDesc) Pipeline {
	ensure_initialized('gfx.make_pipeline(...)')
	return C.sg_make_pipeline(desc)
}

// make_attachments creates an `Attachments` instance from `const_desc`.
// See also: documentation at the top of thirdparty/sokol/sokol_gfx.h
@[inline]
pub fn make_attachments(const_desc &AttachmentsDesc) Attachments {
	ensure_initialized('gfx.make_attachments(...)')
	return C.sg_make_attachments(const_desc)
}

// destroy_buffer releases a buffer created with make_buffer.
@[inline]
pub fn destroy_buffer(buf Buffer) {
	C.sg_destroy_buffer(buf)
}

// destroy_image releases an image created with make_image.
@[inline]
pub fn destroy_image(img Image) {
	C.sg_destroy_image(img)
}

// destroy_sampler releases a sampler created with make_sampler.
@[inline]
pub fn destroy_sampler(smp Sampler) {
	C.sg_destroy_sampler(smp)
}

// destroy_shader releases a shader created with make_shader.
@[inline]
pub fn destroy_shader(shd Shader) {
	C.sg_destroy_shader(shd)
}

// destroy_pipeline releases a pipeline created with make_pipeline.
@[inline]
pub fn destroy_pipeline(pip Pipeline) {
	C.sg_destroy_pipeline(pip)
}

// destroy_attachments destroys the `atts` `Attachments`
// See also: documentation at the top of thirdparty/sokol/sokol_gfx.h
@[inline]
pub fn destroy_attachments(atts Attachments) {
	C.sg_destroy_attachments(atts)
}

// update_buffer overwrites part of a buffer with data without re-creating it.
@[inline]
pub fn update_buffer(buf Buffer, data &Range) {
	C.sg_update_buffer(buf, data)
}

// update_image overwrites part of an image with data.
@[inline]
pub fn update_image(img Image, data &ImageData) {
	C.sg_update_image(img, data)
}

// append_buffer appends data to a buffer and returns the byte offset of the appended data.
@[inline]
pub fn append_buffer(buf Buffer, data &Range) int {
	return C.sg_append_buffer(buf, data)
}

// query_buffer_overflow reports whether the last append_buffer call overflowed.
@[inline]
pub fn query_buffer_overflow(buf Buffer) bool {
	return C.sg_query_buffer_overflow(buf)
}

// query_buffer_will_overflow reports whether appending size bytes would overflow buf.
@[inline]
pub fn query_buffer_will_overflow(buf Buffer, size uint) bool {
	return C.sg_query_buffer_will_overflow(buf, size)
}

// rendering functions

// begin_pass begins a rendering pass.
// See also: documentation at the top of thirdparty/sokol/sokol_gfx.h
@[inline]
pub fn begin_pass(const_pass &Pass) {
	C.sg_begin_pass(const_pass)
}

// apply_viewport sets the viewport rectangle in pixels.
@[inline]
pub fn apply_viewport(x int, y int, width int, height int, origin_top_left bool) {
	C.sg_apply_viewport(x, y, width, height, origin_top_left)
}

// apply_scissor_rect sets the scissor rectangle in pixels.
@[inline]
pub fn apply_scissor_rect(x int, y int, width int, height int, origin_top_left bool) {
	C.sg_apply_scissor_rect(x, y, width, height, origin_top_left)
}

// apply_pipeline binds a pipeline for the following draw calls.
@[inline]
pub fn apply_pipeline(pip Pipeline) {
	C.sg_apply_pipeline(pip)
}

// apply_bindings binds vertex and index buffers, images and samplers.
@[inline]
pub fn apply_bindings(bindings &Bindings) {
	C.sg_apply_bindings(bindings)
}

// apply_uniforms uploads uniform data for a shader stage and uniform block.
@[inline]
pub fn apply_uniforms(stage ShaderStage, ub_index int, data &Range) {
	C.sg_apply_uniforms(stage, ub_index, data)
}

// draw issues a draw call for num_elements starting at base_element, repeated num_instances times.
@[inline]
pub fn draw(base_element int, num_elements int, num_instances int) {
	C.sg_draw(base_element, num_elements, num_instances)
}

// end_pass finishes the current render pass.
@[inline]
pub fn end_pass() {
	C.sg_end_pass()
}

// commit submits the recorded passes and commands to the GPU.
@[inline]
pub fn commit() {
	C.sg_commit()
}

// flush submits all GPU work recorded so far in the current frame and waits
// until the GPU has finished it. It must be called outside of a pass.
// Later passes of the same frame continue normally.
@[inline]
pub fn flush() bool {
	return C.sg_v_flush()
}

// read_image copies a `width` x `height` rectangle of a single-sampled 2D
// image, including a render target, into `pixels` with a row stride of
// `pitch` bytes. It waits for all previously recorded GPU work, so it must
// be called outside of a pass. It returns false for unsupported images and
// on backends without readback support (currently D3D11 and WebGPU).
@[inline]
pub fn read_image(img Image, x int, y int, width int, height int, pixels voidptr, pitch int) bool {
	return C.sg_v_read_image(img, x, y, width, height, pixels, pitch)
}

// write_image replaces a rectangle of a single-sampled 2D image, including a
// render target, with `pixels` (row stride `pitch` bytes). The new contents
// are visible to every pass started afterwards. It must be called outside of
// a pass and returns false for unsupported images and backends.
@[inline]
pub fn write_image(img Image, x int, y int, width int, height int, pixels voidptr, pitch int) bool {
	return C.sg_v_write_image(img, x, y, width, height, pixels, pitch)
}

// mtl_set_shader_compile_options selects the Metal Shading Language version
// (for example `2, 3` for MSL 2.3) and fast-math mode for shaders created
// from source code afterwards. `language_major == 0` restores the Metal
// defaults. Other backends ignore it. Floating-point results depend on these
// options, so shaders that must reproduce another renderer's pixels exactly
// need that renderer's settings.
@[inline]
pub fn mtl_set_shader_compile_options(language_major int, language_minor int, fast_math bool) {
	C.sg_v_mtl_set_shader_compile_options(language_major, language_minor, fast_math)
}

// getting information
@[inline]
pub fn query_desc() Desc {
	return C.sg_query_desc()
}

// query_backend returns the graphics backend in use (GLCORE, D3D11, METAL, ...).
@[inline]
pub fn query_backend() Backend {
	unsafe {
		return Backend(C.sg_query_backend())
	}
}

// query_features returns the feature flags supported by the backend.
@[inline]
pub fn query_features() Features {
	return C.sg_query_features()
}

// query_limits returns the resource limits of the backend.
@[inline]
pub fn query_limits() Limits {
	return C.sg_query_limits()
}

// query_pixelformat returns information about a pixel format.
@[inline]
pub fn query_pixelformat(fmt PixelFormat) PixelFormatInfo {
	return C.sg_query_pixelformat(fmt)
}

// get current state of a resource (INITIAL, ALLOC, VALID, FAILED, INVALID)
@[inline]
pub fn query_buffer_state(buf Buffer) ResourceState {
	return ResourceState(C.sg_query_buffer_state(buf))
}

// query_image_state returns the lifecycle state of an image resource.
@[inline]
pub fn query_image_state(img Image) ResourceState {
	return ResourceState(C.sg_query_image_state(img))
}

// query_sampler_state returns the lifecycle state of a sampler resource.
@[inline]
pub fn query_sampler_state(smp Sampler) ResourceState {
	return ResourceState(C.sg_query_sampler_state(smp))
}

// query_shader_state returns the lifecycle state of a shader resource.
@[inline]
pub fn query_shader_state(shd Shader) ResourceState {
	return ResourceState(C.sg_query_shader_state(shd))
}

// query_pipeline_state returns the lifecycle state of a pipeline resource.
@[inline]
pub fn query_pipeline_state(pip Pipeline) ResourceState {
	return ResourceState(C.sg_query_pipeline_state(pip))
}

// query_attachments_state returns the current state of a resource (INITIAL, ALLOC, VALID, FAILED, INVALID)
// See also: documentation at the top of thirdparty/sokol/sokol_gfx.h
@[inline]
pub fn query_attachments_state(atts Attachments) ResourceState {
	return ResourceState(C.sg_query_attachments_state(atts))
}

// get runtime information about a resource
@[inline]
pub fn query_buffer_info(buf Buffer) BufferInfo {
	return C.sg_query_buffer_info(buf)
}

// query_image_info returns runtime information about an image.
@[inline]
pub fn query_image_info(img Image) ImageInfo {
	return C.sg_query_image_info(img)
}

// query_sampler_info returns runtime information about a sampler.
@[inline]
pub fn query_sampler_info(smp Sampler) SamplerInfo {
	return C.sg_query_sampler_info(smp)
}

// query_shader_info returns runtime information about a shader.
@[inline]
pub fn query_shader_info(shd Shader) ShaderInfo {
	return C.sg_query_shader_info(shd)
}

// query_pipeline_info returns runtime information about a pipeline.
@[inline]
pub fn query_pipeline_info(pip Pipeline) PipelineInfo {
	return C.sg_query_pipeline_info(pip)
}

// query_attachments_info returns runtime information about the `atts` / `Attachments`.
// See also: documentation at the top of thirdparty/sokol/sokol_gfx.h
@[inline]
pub fn query_attachments_info(atts Attachments) AttachmentsInfo {
	return C.sg_query_attachments_info(atts)
}

// Resource descriptors returned here contain Sokol-owned diagnostic pointers
// and must be treated as borrowed snapshots.
@[inline]
pub fn query_buffer_desc(buf Buffer) BufferDesc {
	return C.sg_query_buffer_desc(buf)
}

// query_image_desc returns the descriptor an image was created with.
@[inline]
pub fn query_image_desc(img Image) ImageDesc {
	return C.sg_query_image_desc(img)
}

// query_sampler_desc returns the descriptor a sampler was created with.
@[inline]
pub fn query_sampler_desc(smp Sampler) SamplerDesc {
	return C.sg_query_sampler_desc(smp)
}

// query_shader_desc returns the descriptor a shader was created with.
@[inline]
pub fn query_shader_desc(shd Shader) ShaderDesc {
	return C.sg_query_shader_desc(shd)
}

// query_pipeline_desc returns the descriptor a pipeline was created with.
@[inline]
pub fn query_pipeline_desc(pip Pipeline) PipelineDesc {
	return C.sg_query_pipeline_desc(pip)
}

// query_attachments_desc returns the descriptor an attachments object was created with.
@[inline]
pub fn query_attachments_desc(atts Attachments) AttachmentsDesc {
	return C.sg_query_attachments_desc(atts)
}

// Get the creation descriptor for a buffer handle with pinned-Sokol defaults applied.
@[inline]
pub fn query_buffer_defaults(buf &Buffer) BufferDesc {
	desc := query_buffer_desc(*buf)
	return query_buffer_desc_defaults(&desc)
}

// Get a buffer creation descriptor with pinned-Sokol defaults applied.
@[inline]
pub fn query_buffer_desc_defaults(desc &BufferDesc) BufferDesc {
	return C.sg_query_buffer_defaults(desc)
}

// Get the creation descriptor for an image handle with pinned-Sokol defaults applied.
@[inline]
pub fn query_image_defaults(img &Image) ImageDesc {
	desc := query_image_desc(*img)
	return query_image_desc_defaults(&desc)
}

// Get an image creation descriptor with pinned-Sokol defaults applied.
@[inline]
pub fn query_image_desc_defaults(desc &ImageDesc) ImageDesc {
	return C.sg_query_image_defaults(desc)
}

// query_sampler_defaults fills unset fields of a sampler descriptor with the backend defaults.
@[inline]
pub fn query_sampler_defaults(desc &SamplerDesc) SamplerDesc {
	return C.sg_query_sampler_defaults(desc)
}

// Get the creation descriptor for a shader handle with pinned-Sokol defaults applied.
@[inline]
pub fn query_shader_defaults(shd &Shader) ShaderDesc {
	desc := query_shader_desc(*shd)
	return query_shader_desc_defaults(&desc)
}

// Get a shader creation descriptor with pinned-Sokol defaults applied.
@[inline]
pub fn query_shader_desc_defaults(desc &ShaderDesc) ShaderDesc {
	return C.sg_query_shader_defaults(desc)
}

// Get the creation descriptor for a pipeline handle with pinned-Sokol defaults applied.
@[inline]
pub fn query_pipeline_defaults(pip &Pipeline) PipelineDesc {
	desc := query_pipeline_desc(*pip)
	return query_pipeline_desc_defaults(&desc)
}

// Get a pipeline creation descriptor with pinned-Sokol defaults applied.
@[inline]
pub fn query_pipeline_desc_defaults(desc &PipelineDesc) PipelineDesc {
	return C.sg_query_pipeline_defaults(desc)
}

// query_attachments_defaults returns `AttachmentsDesc` with default values replaced.
// See also: documentation at the top of thirdparty/sokol/sokol_gfx.h
@[inline]
pub fn query_attachments_defaults(desc &AttachmentsDesc) AttachmentsDesc {
	return C.sg_query_attachments_defaults(desc)
}

// frame stats

// enable_frame_stats enables the sokol frame statistics.
@[inline]
pub fn enable_frame_stats() {
	C.sg_enable_frame_stats()
}

// disable_frame_stats disables the sokol frame statistics.
@[inline]
pub fn disable_frame_stats() {
	C.sg_disable_frame_stats()
}

// frame_stats_enabled returns `true` if the sokol frame statistics is enabled.
@[inline]
pub fn frame_stats_enabled() bool {
	return C.sg_frame_stats_enabled()
}

// query_frame_stats returns the sokol frame statistics for the current frame.
@[inline]
pub fn query_frame_stats() FrameStats {
	return C.sg_query_frame_stats()
}

// add_commit_listener registers a callback that fires at sg_commit time.
// Used by the gg V renderer to rewind per-frame buffers.
@[inline]
pub fn add_commit_listener(listener CommitListener) bool {
	return C.sg_add_commit_listener(listener)
}

// remove_commit_listener removes a previously registered commit listener.
@[inline]
pub fn remove_commit_listener(listener CommitListener) bool {
	return C.sg_remove_commit_listener(listener)
}
