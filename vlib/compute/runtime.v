module compute

// Capability names an optional device feature a backend can report.
pub enum Capability {
	execute
	host_memory
}

// BufferUsage describes how a buffer is used.
pub enum BufferUsage {
	storage
	uniform
	staging
}

// TextureFormat is the pixel format of a 2D texture.
pub enum TextureFormat {
	rgba8_unorm
	r32_float
	r32_uint
	rgba32_float
}

// bytes_per_texel returns the storage size of one pixel.
pub fn (format TextureFormat) bytes_per_texel() int {
	return match format {
		.rgba8_unorm { 4 }
		.r32_float { 4 }
		.r32_uint { 4 }
		.rgba32_float { 16 }
	}
}

// checked_texture_size computes the pixel data size of a texture in u64 and
// rejects dimensions or products that cannot be represented as an int.
pub fn checked_texture_size(width int, height int, format TextureFormat) !int {
	if width <= 0 || height <= 0 {
		return error('compute: texture dimensions must be positive, got ${width}x${height}')
	}
	bpt := u64(format.bytes_per_texel())
	// Divide before multiplying so even u64 cannot overflow for huge dimensions.
	if u64(width) > (u64(max_int) / bpt) / u64(height) {
		return error('compute: texture size exceeds limit ${max_int} bytes')
	}
	return int(u64(width) * u64(height) * bpt)
}

// SamplerFilter selects nearest or linear sampling.
pub enum SamplerFilter {
	nearest
	linear
}

// SamplerAddressMode selects the behavior outside the 0..1 texture range.
pub enum SamplerAddressMode {
	clamp_to_edge
	repeat
	mirror_repeat
}

// SamplerDesc describes how a texture is sampled.
pub struct SamplerDesc {
pub:
	filter  SamplerFilter      = .linear
	address SamplerAddressMode = .clamp_to_edge
}

// DeviceInfo describes a device and the capabilities it reports.
pub struct DeviceInfo {
pub:
	name         string
	backend      string
	capabilities []Capability
}

// CommandKind identifies one recorded device command.
pub enum CommandKind {
	begin_pass
	set_pipeline
	bind_buffer
	bind_texture
	bind_sampler
	dispatch
	end_pass
}

// Command is one recorded device command. Only the fields relevant to `kind`
// are set.
pub struct Command {
pub:
	kind        CommandKind
	pipeline_id int
	buffer_id   int
	texture_id  int
	sampler_id  int
	binding     string
	workgroups  []u32
}

// Backend is the implementation contract behind a Device. Buffers, programs
// and pipelines are identified by integer handles owned by the backend.
pub interface Backend {
	name() string
	info() DeviceInfo
	read_buffer(id int, offset int, size int) ![]u8
	read_texture(id int) ![]u8
mut:
	create_buffer(size int, usage BufferUsage) !int
	destroy_buffer(id int) !
	write_buffer(id int, offset int, data []u8) !
	create_texture(width int, height int, format TextureFormat) !int
	destroy_texture(id int) !
	write_texture(id int, data []u8) !
	create_sampler(desc SamplerDesc) !int
	destroy_sampler(id int) !
	register_program(metadata ProgramMetadata) !int
	register_pipeline(program_id int, entry string) !int
	destroy_program(id int) !
	destroy_pipeline(id int) !
	submit(commands []Command) !int
	wait_event(id int) !
	close() !
}

// Device is the host-side entry point: it owns a backend and creates the
// resources that shaders are bound to.
pub struct Device {
mut:
	backend Backend
}

// new_device wraps `backend` in a Device.
pub fn new_device(backend Backend) Device {
	return Device{
		backend: backend
	}
}

// info returns the backend's device description.
pub fn (d Device) info() DeviceInfo {
	return d.backend.info()
}

// supports reports whether the device advertises `capability`.
pub fn (d Device) supports(capability Capability) bool {
	return capability in d.info().capabilities
}

// close releases the backend and every resource it still owns. Waiting on
// outstanding events first is the caller's responsibility.
pub fn (mut d Device) close() ! {
	d.backend.close()!
}

// buffer allocates a device buffer of `size` bytes.
pub fn (mut d Device) buffer(size int, usage BufferUsage) !Buffer {
	if size <= 0 {
		return error('compute: buffer size must be positive, got ${size}')
	}
	id := d.backend.create_buffer(size, usage)!
	return Buffer{
		size:    size
		usage:   usage
		id:      id
		backend: d.backend
	}
}

// command_buffer creates an empty command buffer.
pub fn (d Device) command_buffer() CommandBuffer {
	return CommandBuffer{}
}

// texture allocates a 2D texture.
pub fn (mut d Device) texture(width int, height int, format TextureFormat) !Texture {
	_ := checked_texture_size(width, height, format)!
	id := d.backend.create_texture(width, height, format)!
	return Texture{
		width:   width
		height:  height
		format:  format
		id:      id
		backend: d.backend
	}
}

// sampler creates a sampler that describes how textures are read.
pub fn (mut d Device) sampler(desc SamplerDesc) !Sampler {
	id := d.backend.create_sampler(desc)!
	return Sampler{
		desc:    desc
		id:      id
		backend: d.backend
	}
}

// submit sends the recorded commands to the backend and returns an event that
// completes when the work does. The command buffer is reset for reuse.
pub fn (mut d Device) submit(mut commands CommandBuffer) !Event {
	if commands.recording {
		return error('compute: cannot submit while a compute pass is recording')
	}
	if commands.commands.len == 0 {
		return error('compute: command buffer is empty')
	}
	id := d.backend.submit(commands.commands)!
	event := Event{
		backend: d.backend
		id:      id
	}
	commands.commands.clear()
	commands.pipeline = none
	return event
}

// program registers compiled program metadata with the device.
pub fn (mut d Device) program(metadata ProgramMetadata) !Program {
	metadata.validate()!
	id := d.backend.register_program(metadata)!
	return Program{
		metadata: metadata
		id:       id
		backend:  d.backend
	}
}

// pipeline creates a compute pipeline for `entry` of `program`.
pub fn (mut d Device) pipeline(program Program, entry string) !Pipeline {
	if program.destroyed {
		return error('compute: program was freed')
	}
	info := program.metadata.entry_point(entry) or {
		return error('compute: program has no entry point ${entry}')
	}
	id := d.backend.register_pipeline(program.id, entry)!
	return Pipeline{
		entry:   info
		id:      id
		backend: d.backend
	}
}

// Buffer is a device-accessible byte range. Upload and download are explicit;
// nothing is copied implicitly.
pub struct Buffer {
pub:
	size  int
	usage BufferUsage
mut:
	id        int
	backend   Backend
	destroyed bool
}

// upload copies `data` into the buffer starting at byte 0.
pub fn (mut b Buffer) upload(data []u8) ! {
	b.check_live()!
	if data.len > b.size {
		return error('compute: upload of ${data.len} bytes exceeds buffer size ${b.size}')
	}
	b.backend.write_buffer(b.id, 0, data)!
}

// download reads the whole buffer into host memory.
pub fn (b Buffer) download() ![]u8 {
	b.check_live()!
	return b.backend.read_buffer(b.id, 0, b.size)
}

// release frees the buffer. Using it afterwards is an error.
pub fn (mut b Buffer) release() ! {
	b.check_live()!
	b.backend.destroy_buffer(b.id)!
	b.destroyed = true
}

fn (b Buffer) check_live() ! {
	if b.destroyed {
		return error('compute: buffer was already freed')
	}
}

// Texture is a 2D image bound to shader resources. Upload and download are
// explicit and use the texture's pixel format.
pub struct Texture {
pub:
	width  int
	height int
	format TextureFormat
mut:
	id        int
	backend   Backend
	destroyed bool
}

// size returns the texture's pixel data size in bytes, or 0 if its dimensions
// overflow. Use checked_texture_size for a checked result.
pub fn (t Texture) size() int {
	return checked_texture_size(t.width, t.height, t.format) or { 0 }
}

// upload copies one image of pixel data into the texture.
pub fn (mut t Texture) upload(data []u8) ! {
	t.check_live()!
	expected := checked_texture_size(t.width, t.height, t.format)!
	if data.len != expected {
		return error('compute: texture upload has ${data.len} bytes, expected ${expected}')
	}
	t.backend.write_texture(t.id, data)!
}

// download reads the whole texture into host memory.
pub fn (t Texture) download() ![]u8 {
	t.check_live()!
	return t.backend.read_texture(t.id)
}

// release frees the texture. Using it afterwards is an error.
pub fn (mut t Texture) release() ! {
	t.check_live()!
	t.backend.destroy_texture(t.id)!
	t.destroyed = true
}

fn (t Texture) check_live() ! {
	if t.destroyed {
		return error('compute: texture was already released')
	}
}

// Sampler describes how a texture is sampled. It owns a backend handle.
pub struct Sampler {
pub:
	desc SamplerDesc
mut:
	id        int
	backend   Backend
	destroyed bool
}

// release frees the sampler. Using it afterwards is an error.
pub fn (mut s Sampler) release() ! {
	if s.destroyed {
		return error('compute: sampler was already released')
	}
	s.backend.destroy_sampler(s.id)!
	s.destroyed = true
}

// Program is compiled metadata registered with a device. It is the source of
// entry points and resource requirements for pipelines.
pub struct Program {
pub:
	metadata ProgramMetadata
mut:
	id        int
	backend   Backend
	destroyed bool
}

// release frees the program. Pipelines created from it must be released first.
pub fn (mut p Program) release() ! {
	if p.destroyed {
		return error('compute: program was already freed')
	}
	p.backend.destroy_program(p.id)!
	p.destroyed = true
}

// Pipeline is one entry point of a program, validated against its reflected
// resource interface.
pub struct Pipeline {
pub:
	entry EntryPointInfo
mut:
	id        int
	backend   Backend
	destroyed bool
}

// release frees the pipeline.
pub fn (mut p Pipeline) release() ! {
	if p.destroyed {
		return error('compute: pipeline was already freed')
	}
	p.backend.destroy_pipeline(p.id)!
	p.destroyed = true
}

// CommandBuffer records commands for later submission. It does not own device
// resources and executes nothing by itself.
pub struct CommandBuffer {
mut:
	commands  []Command
	recording bool
	pipeline  ?Pipeline
}

// begin_compute_pass starts recording.
pub fn (mut c CommandBuffer) begin_compute_pass() ! {
	if c.recording {
		return error('compute: a compute pass is already recording')
	}
	c.recording = true
	c.commands << Command{
		kind: .begin_pass
	}
}

// set_pipeline selects the pipeline used by later dispatch commands.
pub fn (mut c CommandBuffer) set_pipeline(pipeline Pipeline) ! {
	c.require_recording()!
	if pipeline.destroyed {
		return error('compute: pipeline was freed')
	}
	c.pipeline = pipeline
	c.commands << Command{
		kind:        .set_pipeline
		pipeline_id: pipeline.id
	}
}

// bind_buffer binds `buffer` to the pipeline resource named `name`. When the
// entry point has reflected resources, the name must match a buffer resource
// and the buffer must be large enough for it.
pub fn (mut c CommandBuffer) bind_buffer(name string, buffer Buffer) ! {
	c.require_recording()!
	if name == '' {
		return error('compute: binding name must not be empty')
	}
	if buffer.destroyed {
		return error('compute: buffer was freed')
	}
	pipeline := c.pipeline or { return error('compute: bind_buffer before set_pipeline') }
	resource := c.find_resource(pipeline, name, 'buffer')!
	if u64(buffer.size) < resource.minimum_size {
		return error('compute: buffer for ${name} has ${buffer.size} bytes, needs at least ${resource.minimum_size}')
	}
	c.commands << Command{
		kind:      .bind_buffer
		buffer_id: buffer.id
		binding:   name
	}
}

// bind_texture binds `texture` to the pipeline resource named `name`.
pub fn (mut c CommandBuffer) bind_texture(name string, texture Texture) ! {
	c.require_recording()!
	if name == '' {
		return error('compute: binding name must not be empty')
	}
	if texture.destroyed {
		return error('compute: texture was released')
	}
	pipeline := c.pipeline or { return error('compute: bind_texture before set_pipeline') }
	_ := c.find_resource(pipeline, name, 'texture')!
	c.commands << Command{
		kind:       .bind_texture
		texture_id: texture.id
		binding:    name
	}
}

// bind_sampler binds `sampler` to the pipeline resource named `name`.
pub fn (mut c CommandBuffer) bind_sampler(name string, sampler Sampler) ! {
	c.require_recording()!
	if name == '' {
		return error('compute: binding name must not be empty')
	}
	if sampler.destroyed {
		return error('compute: sampler was released')
	}
	pipeline := c.pipeline or { return error('compute: bind_sampler before set_pipeline') }
	_ := c.find_resource(pipeline, name, 'sampler')!
	c.commands << Command{
		kind:       .bind_sampler
		sampler_id: sampler.id
		binding:    name
	}
}

// find_resource returns the reflected resource `name` when it matches the
// object `class` being bound. An entry point without reflected resources
// returns a zero ResourceInfo.
fn (c CommandBuffer) find_resource(pipeline Pipeline, name string, class string) !ResourceInfo {
	if pipeline.entry.resources.len == 0 {
		return ResourceInfo{}
	}
	for resource in pipeline.entry.resources {
		if resource.name != name {
			continue
		}
		is_texture := resource.kind.contains('texture')
		is_sampler := resource.kind.contains('sampler')
		matches := match class {
			'buffer' { !is_texture && !is_sampler }
			'texture' { is_texture }
			'sampler' { is_sampler }
			else { false }
		}
		if !matches {
			return error('compute: resource ${name} is a ${resource.kind}, not a ${class}')
		}
		return resource
	}
	return error('compute: entry point ${pipeline.entry.name} has no resource ${name}')
}

// dispatch records a dispatch of `workgroups` workgroups.
pub fn (mut c CommandBuffer) dispatch(workgroups []u32) ! {
	c.require_recording()!
	_ := c.pipeline or { return error('compute: dispatch before set_pipeline') }
	if workgroups.len != 3 {
		return error('compute: dispatch needs three workgroup dimensions, got ${workgroups.len}')
	}
	for count in workgroups {
		if count == 0 {
			return error('compute: dispatch workgroup counts must be positive')
		}
	}
	c.commands << Command{
		kind:       .dispatch
		workgroups: workgroups.clone()
	}
}

// end_compute_pass stops recording.
pub fn (mut c CommandBuffer) end_compute_pass() ! {
	if !c.recording {
		return error('compute: no compute pass is recording')
	}
	c.recording = false
	c.commands << Command{
		kind: .end_pass
	}
}

fn (c CommandBuffer) require_recording() ! {
	if !c.recording {
		return error('compute: no compute pass is recording')
	}
}

// Event signals when submitted work has completed.
pub struct Event {
mut:
	backend Backend
	id      int
	done    bool
}

// wait blocks until the event is signalled. Waiting twice is a no-op.
pub fn (mut e Event) wait() ! {
	if e.done {
		return
	}
	e.backend.wait_event(e.id)!
	e.done = true
}
