module compute

// SoftwareBuffer is one host-memory allocation owned by SoftwareBackend.
struct SoftwareBuffer {
mut:
	data  []u8
	usage BufferUsage
}

// SoftwarePipeline records the program entry point a pipeline was created from.
struct SoftwarePipeline {
	program_id int
	entry      string
}

// SoftwareTexture is one host-memory image owned by SoftwareBackend.
struct SoftwareTexture {
	width  int
	height int
	format TextureFormat
	data   []u8
}

// SoftwareBackend implements Backend entirely in host memory. It moves bytes
// between buffers but cannot execute shaders: it does not report the execute
// capability and it rejects dispatch commands.
pub struct SoftwareBackend {
mut:
	buffers       map[int]SoftwareBuffer
	textures      map[int]SoftwareTexture
	samplers      map[int]SamplerDesc
	programs      map[int]ProgramMetadata
	pipelines     map[int]SoftwarePipeline
	next_id       int
	next_event_id int
}

// new_software_backend returns an empty host-memory backend.
pub fn new_software_backend() &SoftwareBackend {
	return &SoftwareBackend{
		buffers:       map[int]SoftwareBuffer{}
		textures:      map[int]SoftwareTexture{}
		samplers:      map[int]SamplerDesc{}
		programs:      map[int]ProgramMetadata{}
		pipelines:     map[int]SoftwarePipeline{}
		next_id:       1
		next_event_id: 1
	}
}

// name returns the backend name.
pub fn (b &SoftwareBackend) name() string {
	return 'software'
}

// info describes the host-memory device this backend exposes.
pub fn (b &SoftwareBackend) info() DeviceInfo {
	return DeviceInfo{
		name:         'host memory'
		backend:      'software'
		capabilities: [Capability.host_memory]
	}
}

fn (b &SoftwareBackend) buffer_at(id int) !SoftwareBuffer {
	return b.buffers[id] or { return error('compute: unknown buffer id ${id}') }
}

fn check_range(kind string, offset int, size int, capacity int) ! {
	if offset < 0 {
		return error('compute: ${kind} offset ${offset} is negative')
	}
	if size < 0 {
		return error('compute: ${kind} size ${size} is negative')
	}
	if offset + size > capacity {
		return error('compute: ${kind} of ${size} bytes at offset ${offset} ' +
			'exceeds buffer size ${capacity}')
	}
}

// read_buffer returns a copy of `size` bytes starting at `offset`, so callers
// cannot mutate backend memory through the result.
pub fn (b &SoftwareBackend) read_buffer(id int, offset int, size int) ![]u8 {
	buffer := b.buffer_at(id)!
	check_range('read', offset, size, buffer.data.len)!
	return buffer.data[offset..offset + size].clone()
}

// create_buffer allocates a zeroed host-memory buffer and returns its id.
pub fn (mut b SoftwareBackend) create_buffer(size int, usage BufferUsage) !int {
	if size <= 0 {
		return error('compute: buffer size must be positive, got ${size}')
	}
	id := b.next_id
	b.next_id++
	b.buffers[id] = SoftwareBuffer{
		data:  []u8{len: size}
		usage: usage
	}
	return id
}

// destroy_buffer releases the buffer with `id`.
pub fn (mut b SoftwareBackend) destroy_buffer(id int) ! {
	if id !in b.buffers {
		return error('compute: unknown buffer id ${id}')
	}
	b.buffers.delete(id)
}

// write_buffer copies `data` into the buffer starting at `offset`.
pub fn (mut b SoftwareBackend) write_buffer(id int, offset int, data []u8) ! {
	mut buffer := b.buffer_at(id)!
	check_range('write', offset, data.len, buffer.data.len)!
	copy(mut buffer.data[offset..offset + data.len], data)
}

fn (b &SoftwareBackend) texture_at(id int) !SoftwareTexture {
	return b.textures[id] or { return error('compute: unknown texture id ${id}') }
}

// create_texture allocates a zeroed host-memory image and returns its id.
pub fn (mut b SoftwareBackend) create_texture(width int, height int, format TextureFormat) !int {
	if width <= 0 || height <= 0 {
		return error('compute: texture dimensions must be positive, got ${width}x${height}')
	}
	id := b.next_id
	b.next_id++
	b.textures[id] = SoftwareTexture{
		width:  width
		height: height
		format: format
		data:   []u8{len: width * height * format.bytes_per_texel()}
	}
	return id
}

// destroy_texture releases the texture with `id`.
pub fn (mut b SoftwareBackend) destroy_texture(id int) ! {
	if id !in b.textures {
		return error('compute: unknown texture id ${id}')
	}
	b.textures.delete(id)
}

// write_texture copies one image of pixel data into the texture with `id`.
pub fn (mut b SoftwareBackend) write_texture(id int, data []u8) ! {
	texture := b.texture_at(id)!
	expected := texture.width * texture.height * texture.format.bytes_per_texel()
	if data.len != expected {
		return error('compute: texture upload has ${data.len} bytes, expected ${expected}')
	}
	b.textures[id] = SoftwareTexture{
		...texture
		data: data.clone()
	}
}

// read_texture returns a copy of the texture's pixel data, so callers cannot
// mutate backend memory through the result.
pub fn (b &SoftwareBackend) read_texture(id int) ![]u8 {
	texture := b.texture_at(id)!
	return texture.data.clone()
}

// create_sampler stores `desc` and returns its id.
pub fn (mut b SoftwareBackend) create_sampler(desc SamplerDesc) !int {
	id := b.next_id
	b.next_id++
	b.samplers[id] = desc
	return id
}

// destroy_sampler releases the sampler with `id`.
pub fn (mut b SoftwareBackend) destroy_sampler(id int) ! {
	if id !in b.samplers {
		return error('compute: unknown sampler id ${id}')
	}
	b.samplers.delete(id)
}

// register_program stores compiled program metadata and returns its id.
pub fn (mut b SoftwareBackend) register_program(metadata ProgramMetadata) !int {
	id := b.next_id
	b.next_id++
	b.programs[id] = metadata
	return id
}

// register_pipeline records `entry` of the already registered program
// `program_id` and returns the pipeline id.
pub fn (mut b SoftwareBackend) register_pipeline(program_id int, entry string) !int {
	metadata := b.programs[program_id] or {
		return error('compute: unknown program id ${program_id}')
	}
	metadata.entry_point(entry) or {
		return error('compute: program ${program_id} has no entry point ${entry}')
	}
	id := b.next_id
	b.next_id++
	b.pipelines[id] = SoftwarePipeline{
		program_id: program_id
		entry:      entry
	}
	return id
}

// destroy_program releases the program with `id`.
pub fn (mut b SoftwareBackend) destroy_program(id int) ! {
	if id !in b.programs {
		return error('compute: unknown program id ${id}')
	}
	b.programs.delete(id)
}

// destroy_pipeline releases the pipeline with `id`.
pub fn (mut b SoftwareBackend) destroy_pipeline(id int) ! {
	if id !in b.pipelines {
		return error('compute: unknown pipeline id ${id}')
	}
	b.pipelines.delete(id)
}

// submit accepts commands that only move data and returns a new event id. A
// dispatch needs an execute-capable backend, which this one is not, so it is
// rejected.
pub fn (mut b SoftwareBackend) submit(commands []Command) !int {
	for command in commands {
		if command.kind == .dispatch {
			return error('compute: the software backend cannot execute shaders; ' +
				'no execute-capable backend is configured')
		}
	}
	id := b.next_event_id
	b.next_event_id++
	return id
}

// wait_event completes immediately: all software backend work is synchronous.
pub fn (mut b SoftwareBackend) wait_event(id int) ! {
	if id <= 0 || id >= b.next_event_id {
		return error('compute: unknown event id ${id}')
	}
}

// close drops every host-memory object the backend owns.
pub fn (mut b SoftwareBackend) close() ! {
	b.buffers.clear()
	b.textures.clear()
	b.samplers.clear()
	b.programs.clear()
	b.pipelines.clear()
}
