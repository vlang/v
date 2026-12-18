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
	binding     string
	workgroups  []u32
}

// Backend is the implementation contract behind a Device. Buffers, programs
// and pipelines are identified by integer handles owned by the backend.
pub interface Backend {
	name() string
	info() DeviceInfo
	read_buffer(id int, offset int, size int) ![]u8
mut:
	create_buffer(size int, usage BufferUsage) !int
	destroy_buffer(id int) !
	write_buffer(id int, offset int, data []u8) !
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
// entry point has reflected resources, the name must match one of them and the
// buffer must be large enough for it.
pub fn (mut c CommandBuffer) bind_buffer(name string, buffer Buffer) ! {
	c.require_recording()!
	if name == '' {
		return error('compute: binding name must not be empty')
	}
	if buffer.destroyed {
		return error('compute: buffer was freed')
	}
	pipeline := c.pipeline or { return error('compute: bind_buffer before set_pipeline') }
	if pipeline.entry.resources.len > 0 {
		mut found := false
		mut minimum_size := u64(0)
		for resource in pipeline.entry.resources {
			if resource.name == name {
				found = true
				minimum_size = resource.minimum_size
				break
			}
		}
		if !found {
			return error('compute: entry point ${pipeline.entry.name} has no resource ${name}')
		}
		if u64(buffer.size) < minimum_size {
			return error('compute: buffer for ${name} has ${buffer.size} bytes, needs at least ${minimum_size}')
		}
	}
	c.commands << Command{
		kind:      .bind_buffer
		buffer_id: buffer.id
		binding:   name
	}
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
