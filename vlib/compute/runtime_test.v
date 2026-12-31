module compute

// RecordedCall is one backend method call: its name and its arguments
// rendered as text so tests can assert on both.
struct RecordedCall {
	name string
	args string
}

// RecordedPipeline is the registration data the recording backend keeps for
// one pipeline handle.
struct RecordedPipeline {
	program_id int
	entry      string
}

// RecordingState is the log shared by every copy of a RecordingBackend. A
// Device owns a copy of its backend, so the state is shared to let a test see
// the calls made through the device.
struct RecordingState {
mut:
	calls        []RecordedCall
	next_id      int
	programs     map[int]ProgramMetadata
	pipelines    map[int]RecordedPipeline
	submissions  [][]Command
	waited       []int
	capabilities []Capability
	read_data    []u8
	submit_error string
}

// RecordingBackend is a Backend that records every call and hands out
// increasing ids instead of talking to hardware.
struct RecordingBackend {
	state shared RecordingState
}

// new_recording_backend returns a backend whose info() reports `capabilities`.
fn new_recording_backend(capabilities []Capability) RecordingBackend {
	return RecordingBackend{
		state: RecordingState{
			next_id:      1
			capabilities: capabilities
		}
	}
}

fn (b RecordingBackend) name() string {
	return 'recording'
}

fn (b RecordingBackend) info() DeviceInfo {
	mut capabilities := []Capability{}
	rlock b.state {
		capabilities = b.state.capabilities.clone()
	}
	return DeviceInfo{
		name:         'recording device'
		backend:      'recording'
		capabilities: capabilities
	}
}

fn (b RecordingBackend) read_buffer(id int, offset int, size int) ![]u8 {
	mut data := []u8{}
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'read_buffer'
			args: 'id=${id} offset=${offset} size=${size}'
		}
		if b.state.read_data.len >= size {
			data = b.state.read_data[..size].clone()
		} else {
			data = []u8{len: size}
		}
	}
	return data
}

fn (mut b RecordingBackend) create_buffer(size int, usage BufferUsage) !int {
	mut id := 0
	lock b.state {
		id = b.state.next_id
		b.state.next_id++
		b.state.calls << RecordedCall{
			name: 'create_buffer'
			args: 'id=${id} size=${size} usage=${usage}'
		}
	}
	return id
}

fn (mut b RecordingBackend) destroy_buffer(id int) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'destroy_buffer'
			args: 'id=${id}'
		}
	}
}

fn (mut b RecordingBackend) write_buffer(id int, offset int, data []u8) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'write_buffer'
			args: 'id=${id} offset=${offset} data=${data}'
		}
	}
}

fn (mut b RecordingBackend) create_texture(width int, height int, format TextureFormat) !int {
	mut id := 0
	lock b.state {
		id = b.state.next_id
		b.state.next_id++
		b.state.calls << RecordedCall{
			name: 'create_texture'
			args: 'id=${id} width=${width} height=${height} format=${format}'
		}
	}
	return id
}

fn (mut b RecordingBackend) destroy_texture(id int) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'destroy_texture'
			args: 'id=${id}'
		}
	}
}

fn (mut b RecordingBackend) write_texture(id int, data []u8) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'write_texture'
			args: 'id=${id} data=${data}'
		}
	}
}

fn (b RecordingBackend) read_texture(id int) ![]u8 {
	mut data := []u8{}
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'read_texture'
			args: 'id=${id}'
		}
		data = b.state.read_data.clone()
	}
	return data
}

fn (mut b RecordingBackend) create_sampler(desc SamplerDesc) !int {
	mut id := 0
	lock b.state {
		id = b.state.next_id
		b.state.next_id++
		b.state.calls << RecordedCall{
			name: 'create_sampler'
			args: 'id=${id} filter=${desc.filter} address=${desc.address}'
		}
	}
	return id
}

fn (mut b RecordingBackend) destroy_sampler(id int) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'destroy_sampler'
			args: 'id=${id}'
		}
	}
}

fn (mut b RecordingBackend) register_program(metadata ProgramMetadata) !int {
	mut id := 0
	lock b.state {
		id = b.state.next_id
		b.state.next_id++
		b.state.programs[id] = metadata
		b.state.calls << RecordedCall{
			name: 'register_program'
			args: 'id=${id} schema_version=${metadata.schema_version}'
		}
	}
	return id
}

fn (mut b RecordingBackend) register_pipeline(program_id int, entry string) !int {
	mut id := 0
	lock b.state {
		id = b.state.next_id
		b.state.next_id++
		b.state.pipelines[id] = RecordedPipeline{
			program_id: program_id
			entry:      entry
		}
		b.state.calls << RecordedCall{
			name: 'register_pipeline'
			args: 'id=${id} program_id=${program_id} entry=${entry}'
		}
	}
	return id
}

fn (mut b RecordingBackend) destroy_program(id int) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'destroy_program'
			args: 'id=${id}'
		}
	}
}

fn (mut b RecordingBackend) destroy_pipeline(id int) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'destroy_pipeline'
			args: 'id=${id}'
		}
	}
}

fn (mut b RecordingBackend) submit(commands []Command) !int {
	mut id := 0
	mut failure := ''
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'submit'
			args: 'commands=${commands.len}'
		}
		failure = b.state.submit_error
		if failure == '' {
			b.state.submissions << commands.clone()
			id = b.state.next_id
			b.state.next_id++
		}
	}
	if failure != '' {
		return error(failure)
	}
	return id
}

fn (mut b RecordingBackend) wait_event(id int) ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'wait_event'
			args: 'id=${id}'
		}
		b.state.waited << id
	}
}

fn (mut b RecordingBackend) close() ! {
	lock b.state {
		b.state.calls << RecordedCall{
			name: 'close'
		}
	}
}

// calls returns a snapshot of the recorded calls in order.
fn (b RecordingBackend) calls() []RecordedCall {
	mut calls := []RecordedCall{}
	rlock b.state {
		calls = b.state.calls.clone()
	}
	return calls
}

// call_names returns the recorded method names in order.
fn (b RecordingBackend) call_names() []string {
	mut names := []string{}
	rlock b.state {
		for call in b.state.calls {
			names << call.name
		}
	}
	return names
}

// call_count returns how many times `name` was recorded.
fn (b RecordingBackend) call_count(name string) int {
	mut count := 0
	rlock b.state {
		for call in b.state.calls {
			if call.name == name {
				count++
			}
		}
	}
	return count
}

// last_call returns the most recent recorded call, or an empty one.
fn (b RecordingBackend) last_call() RecordedCall {
	mut call := RecordedCall{}
	rlock b.state {
		if b.state.calls.len > 0 {
			call = b.state.calls.last()
		}
	}
	return call
}

// program returns the metadata registered for `id`.
fn (b RecordingBackend) program(id int) ?ProgramMetadata {
	mut metadata := ProgramMetadata{}
	mut found := false
	rlock b.state {
		if id in b.state.programs {
			metadata = b.state.programs[id]
			found = true
		}
	}
	if !found {
		return none
	}
	return metadata
}

// pipeline returns the registration kept for pipeline `id`.
fn (b RecordingBackend) pipeline(id int) ?RecordedPipeline {
	mut recorded := RecordedPipeline{}
	mut found := false
	rlock b.state {
		if id in b.state.pipelines {
			recorded = b.state.pipelines[id]
			found = true
		}
	}
	if !found {
		return none
	}
	return recorded
}

// submissions returns the command lists received by successful submits.
fn (b RecordingBackend) submissions() [][]Command {
	mut submissions := [][]Command{}
	rlock b.state {
		submissions = b.state.submissions.clone()
	}
	return submissions
}

// waited returns the event ids passed to wait_event in order.
fn (b RecordingBackend) waited() []int {
	mut waited := []int{}
	rlock b.state {
		waited = b.state.waited.clone()
	}
	return waited
}

// set_submit_error makes later submit calls fail with `message`.
fn (mut b RecordingBackend) set_submit_error(message string) {
	lock b.state {
		b.state.submit_error = message
	}
}

// set_read_data sets the bytes read_buffer returns, truncated to the request.
fn (mut b RecordingBackend) set_read_data(data []u8) {
	lock b.state {
		b.state.read_data = data.clone()
	}
}

// runtime_program_metadata returns valid metadata whose `main` entry point
// reflects one 16-byte `values` resource.
fn runtime_program_metadata() ProgramMetadata {
	return ProgramMetadata{
		schema_version: metadata_schema_version
		source:         SourceInfo{
			language: 'slang'
			compiler: 'slangc'
		}
		targets:        [
			TargetInfo{
				format:        'spirv'
				artifact_path: 'main.spv'
			},
		]
		entry_points:   [
			EntryPointInfo{
				name:           'main'
				stage:          'compute'
				workgroup_size: [u32(4), 2, 1]
				resources:      [
					ResourceInfo{
						name:         'values'
						kind:         'storage_buffer'
						access:       'read_write'
						minimum_size: 16
					},
				]
			},
		]
	}
}

fn test_device_info_reports_capabilities() {
	rec := new_recording_backend([.execute, .host_memory])
	device := new_device(rec)
	info := device.info()
	assert info.name == 'recording device'
	assert info.backend == 'recording'
	assert info.capabilities.len == 2
	assert Capability.execute in info.capabilities
	assert Capability.host_memory in info.capabilities
	assert device.supports(.execute)
	assert device.supports(.host_memory)
}

fn test_device_supports_absent_capability() {
	device := new_device(new_recording_backend([]))
	assert !device.supports(.execute)
	assert !device.supports(.host_memory)
}

fn test_buffer_lifecycle_records_backend_calls() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	mut buffer := device.buffer(8, .storage)!
	assert rec.calls().len == 1
	assert rec.last_call() == RecordedCall{
		name: 'create_buffer'
		args: 'id=${buffer.id} size=8 usage=storage'
	}
	buffer.upload([u8(1), 2, 3])!
	assert rec.last_call() == RecordedCall{
		name: 'write_buffer'
		args: 'id=${buffer.id} offset=0 data=[1, 2, 3]'
	}
	read_data := [u8(1), 2, 3, 4, 5, 6, 7, 8]
	rec.set_read_data(read_data)
	downloaded := buffer.download()!
	assert downloaded == read_data
	assert rec.last_call() == RecordedCall{
		name: 'read_buffer'
		args: 'id=${buffer.id} offset=0 size=8'
	}
	buffer.release()!
	assert rec.last_call() == RecordedCall{
		name: 'destroy_buffer'
		args: 'id=${buffer.id}'
	}
	assert rec.call_names() == ['create_buffer', 'write_buffer', 'read_buffer', 'destroy_buffer']
	assert rec.call_count('create_buffer') == 1
}

fn test_buffer_rejects_use_after_free() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	mut buffer := device.buffer(4, .staging)!
	buffer.release()!
	before := rec.calls().len
	if _ := buffer.upload([u8(1)]) {
		assert false, 'upload after free was accepted'
	} else {
		assert err.msg().contains('already freed')
	}
	if _ := buffer.download() {
		assert false, 'download after free was accepted'
	} else {
		assert err.msg().contains('already freed')
	}
	if _ := buffer.release() {
		assert false, 'double free was accepted'
	} else {
		assert err.msg().contains('already freed')
	}
	assert rec.calls().len == before, 'a use after free reached the backend'
}

fn test_buffer_rejects_oversized_upload_before_backend() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	mut buffer := device.buffer(4, .storage)!
	before := rec.calls().len
	if _ := buffer.upload([u8(0), 1, 2, 3, 4]) {
		assert false, 'an oversized upload was accepted'
	} else {
		assert err.msg().contains('upload of 5 bytes exceeds buffer size 4')
	}
	assert rec.calls().len == before, 'a rejected upload reached the backend'
}

fn test_program_rejects_invalid_metadata_before_backend() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	mut metadata := runtime_program_metadata()
	metadata.schema_version = metadata_schema_version + 1
	if _ := device.program(metadata) {
		assert false, 'invalid metadata was registered'
	} else {
		assert err.msg().contains('unsupported compute metadata schema version')
	}
	assert rec.calls().len == 0, 'invalid metadata reached the backend'
}

fn test_program_registers_metadata_and_rejects_double_free() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	metadata := runtime_program_metadata()
	mut program := device.program(metadata)!
	assert rec.last_call().name == 'register_program'
	assert rec.last_call().args.contains('id=${program.id}')
	registered := rec.program(program.id) or {
		assert false, 'program metadata was not stored'
		return
	}
	assert registered == metadata
	program.release()!
	if _ := program.release() {
		assert false, 'double free was accepted'
	} else {
		assert err.msg().contains('already freed')
	}
	assert rec.call_names() == ['register_program', 'destroy_program']
}

fn test_pipeline_requires_known_entry_point() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	program := device.program(runtime_program_metadata())!
	if _ := device.pipeline(program, 'missing') {
		assert false, 'a pipeline for an unknown entry point was created'
	} else {
		assert err.msg().contains('no entry point missing')
	}
	assert rec.call_names() == ['register_program'], 'a rejected pipeline reached the backend'
}

fn test_pipeline_rejects_freed_program() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	mut program := device.program(runtime_program_metadata())!
	program.release()!
	if _ := device.pipeline(program, 'main') {
		assert false, 'a pipeline from a freed program was created'
	} else {
		assert err.msg().contains('program was freed')
	}
	assert rec.call_names() == ['register_program', 'destroy_program']
}

fn test_pipeline_registers_entry_and_rejects_double_free() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	program := device.program(runtime_program_metadata())!
	mut pipeline := device.pipeline(program, 'main')!
	assert pipeline.entry.name == 'main'
	assert rec.last_call() == RecordedCall{
		name: 'register_pipeline'
		args: 'id=${pipeline.id} program_id=${program.id} entry=main'
	}
	registered := rec.pipeline(pipeline.id) or {
		assert false, 'pipeline registration was not stored'
		return
	}
	assert registered.program_id == program.id
	assert registered.entry == 'main'
	pipeline.release()!
	if _ := pipeline.release() {
		assert false, 'double free was accepted'
	} else {
		assert err.msg().contains('already freed')
	}
	assert rec.call_names() == ['register_program', 'register_pipeline', 'destroy_pipeline']
}

fn test_command_buffer_rejects_calls_before_begin() ! {
	mut device := new_device(new_recording_backend([]))
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	buffer := device.buffer(16, .storage)!
	mut cb := device.command_buffer()
	if _ := cb.set_pipeline(pipeline) {
		assert false, 'set_pipeline before begin was accepted'
	} else {
		assert err.msg().contains('no compute pass is recording')
	}
	if _ := cb.bind_buffer('values', buffer) {
		assert false, 'bind_buffer before begin was accepted'
	} else {
		assert err.msg().contains('no compute pass is recording')
	}
	if _ := cb.dispatch([u32(1), 1, 1]) {
		assert false, 'dispatch before begin was accepted'
	} else {
		assert err.msg().contains('no compute pass is recording')
	}
	if _ := cb.end_compute_pass() {
		assert false, 'end_compute_pass before begin was accepted'
	} else {
		assert err.msg().contains('no compute pass is recording')
	}
	assert cb.commands.len == 0
}

fn test_command_buffer_rejects_double_begin() ! {
	mut device := new_device(new_recording_backend([]))
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	if _ := cb.begin_compute_pass() {
		assert false, 'a second begin was accepted'
	} else {
		assert err.msg().contains('already recording')
	}
	assert cb.commands.len == 1
}

fn test_command_buffer_rejects_bind_before_set_pipeline() ! {
	mut device := new_device(new_recording_backend([]))
	buffer := device.buffer(16, .storage)!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	if _ := cb.bind_buffer('values', buffer) {
		assert false, 'bind_buffer before set_pipeline was accepted'
	} else {
		assert err.msg().contains('bind_buffer before set_pipeline')
	}
}

fn test_command_buffer_rejects_empty_binding_name() ! {
	mut device := new_device(new_recording_backend([]))
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	buffer := device.buffer(16, .storage)!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	cb.set_pipeline(pipeline)!
	if _ := cb.bind_buffer('', buffer) {
		assert false, 'an empty binding name was accepted'
	} else {
		assert err.msg().contains('binding name must not be empty')
	}
}

fn test_command_buffer_rejects_invalid_dispatch_dimensions() ! {
	mut device := new_device(new_recording_backend([]))
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	cb.set_pipeline(pipeline)!
	if _ := cb.dispatch([u32(1), 2]) {
		assert false, 'a two-dimensional dispatch was accepted'
	} else {
		assert err.msg().contains('three workgroup dimensions, got 2')
	}
	if _ := cb.dispatch([]u32{}) {
		assert false, 'a zero-dimensional dispatch was accepted'
	} else {
		assert err.msg().contains('three workgroup dimensions, got 0')
	}
	cb.dispatch([u32(1), 1, 1])!
	assert cb.commands.last().workgroups == [u32(1), 1, 1]
}

fn test_command_buffer_rejects_zero_workgroup_count() ! {
	mut device := new_device(new_recording_backend([]))
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	cb.set_pipeline(pipeline)!
	if _ := cb.dispatch([u32(1), 0, 1]) {
		assert false, 'a zero workgroup count was accepted'
	} else {
		assert err.msg().contains('workgroup counts must be positive')
	}
}

fn test_command_buffer_rejects_dispatch_before_set_pipeline() ! {
	mut device := new_device(new_recording_backend([]))
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	if _ := cb.dispatch([u32(1), 1, 1]) {
		assert false, 'dispatch before set_pipeline was accepted'
	} else {
		assert err.msg().contains('dispatch before set_pipeline')
	}
}

fn test_command_buffer_rejects_freed_pipeline() ! {
	mut device := new_device(new_recording_backend([]))
	program := device.program(runtime_program_metadata())!
	mut pipeline := device.pipeline(program, 'main')!
	pipeline.release()!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	if _ := cb.set_pipeline(pipeline) {
		assert false, 'a freed pipeline was set'
	} else {
		assert err.msg().contains('pipeline was freed')
	}
}

fn test_command_buffer_rejects_freed_buffer() ! {
	mut device := new_device(new_recording_backend([]))
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	mut buffer := device.buffer(16, .storage)!
	buffer.release()!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	cb.set_pipeline(pipeline)!
	if _ := cb.bind_buffer('values', buffer) {
		assert false, 'a freed buffer was bound'
	} else {
		assert err.msg().contains('buffer was freed')
	}
}

fn test_bind_buffer_validates_reflected_resources() ! {
	mut device := new_device(new_recording_backend([]))
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	small := device.buffer(8, .storage)!
	exact := device.buffer(16, .storage)!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	cb.set_pipeline(pipeline)!
	if _ := cb.bind_buffer('missing', exact) {
		assert false, 'an unknown binding name was accepted'
	} else {
		assert err.msg().contains('has no resource missing')
	}
	if _ := cb.bind_buffer('values', small) {
		assert false, 'an undersized buffer was bound'
	} else {
		assert err.msg().contains('8 bytes')
		assert err.msg().contains('needs at least 16')
	}
	cb.bind_buffer('values', exact)!
	assert cb.commands.last().kind == .bind_buffer
	assert cb.commands.last().binding == 'values'
	assert cb.commands.last().buffer_id == exact.id
}

fn test_full_pass_records_and_submits() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	buffer := device.buffer(16, .storage)!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	cb.set_pipeline(pipeline)!
	cb.bind_buffer('values', buffer)!
	cb.dispatch([u32(4), 2, 1])!
	cb.end_compute_pass()!
	mut event := device.submit(mut cb)!
	submissions := rec.submissions()
	assert submissions.len == 1
	submitted := submissions[0]
	assert submitted.len == 5
	assert submitted[0].kind == .begin_pass
	assert submitted[1].kind == .set_pipeline
	assert submitted[2].kind == .bind_buffer
	assert submitted[3].kind == .dispatch
	assert submitted[4].kind == .end_pass
	assert submitted[0] == Command{
		kind: .begin_pass
	}
	assert submitted[1] == Command{
		kind:        .set_pipeline
		pipeline_id: pipeline.id
	}
	assert submitted[2] == Command{
		kind:      .bind_buffer
		buffer_id: buffer.id
		binding:   'values'
	}
	assert submitted[3] == Command{
		kind:       .dispatch
		workgroups: [u32(4), 2, 1]
	}
	assert submitted[4] == Command{
		kind: .end_pass
	}
	event.wait()!
	assert rec.waited() == [event.id]
	event.wait()!
	assert rec.waited() == [event.id], 'a second wait reached the backend'
	assert cb.commands.len == 0
	if leftover := cb.pipeline {
		assert false, 'pipeline survived submit: ${leftover.entry.name}'
	}
}

fn test_dispatch_copies_workgroups() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	buffer := device.buffer(16, .storage)!
	mut commands := device.command_buffer()
	commands.begin_compute_pass()!
	commands.set_pipeline(pipeline)!
	commands.bind_buffer('values', buffer)!
	mut workgroups := [u32(4), 2, 1]
	commands.dispatch(workgroups)!
	workgroups[0] = 99
	commands.end_compute_pass()!
	mut event := device.submit(mut commands)!
	event.wait()!
	submitted := rec.submissions()[0]
	assert submitted[3].workgroups == [u32(4), 2, 1], 'the command kept the caller array'
}

fn test_texture_and_sampler_lifecycle() ! {
	mut rec := new_recording_backend([])
	mut device := new_device(rec)
	mut texture := device.texture(2, 2, .rgba8_unorm)!
	assert texture.size() == 16
	texture.upload([u8(1), 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16])!
	rec.set_read_data([u8(9), 8])
	assert texture.download()! == [u8(9), 8]
	mut sampler := device.sampler(SamplerDesc{
		filter:  .nearest
		address: .repeat
	})!
	mut program := device.program(runtime_program_metadata())!
	mut pipeline := device.pipeline(program, 'main')!
	mut commands := device.command_buffer()
	commands.begin_compute_pass()!
	commands.set_pipeline(pipeline)!
	if _ := commands.bind_texture('values', texture) {
		assert false, 'a texture was bound to a buffer resource'
	} else {
		assert err.msg().contains('not a texture')
	}
	commands.end_compute_pass()!
	texture.release()!
	if _ := texture.download() {
		assert false, 'a released texture was readable'
	} else {
		assert err.msg().contains('already released')
	}
	sampler.release()!
	if _ := sampler.release() {
		assert false, 'a sampler was released twice'
	} else {
		assert err.msg().contains('already released')
	}
	pipeline.release()!
	program.release()!
	assert rec.call_names() == ['create_texture', 'write_texture', 'read_texture', 'create_sampler',
		'register_program', 'register_pipeline', 'destroy_texture', 'destroy_sampler',
		'destroy_pipeline', 'destroy_program']
}

fn test_submit_rejects_empty_command_buffer() ! {
	mut device := new_device(new_recording_backend([]))
	mut cb := device.command_buffer()
	if _ := device.submit(mut cb) {
		assert false, 'an empty command buffer was submitted'
	} else {
		assert err.msg().contains('command buffer is empty')
	}
}

fn test_submit_rejects_recording_command_buffer() ! {
	mut device := new_device(new_recording_backend([]))
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	if _ := device.submit(mut cb) {
		assert false, 'a recording command buffer was submitted'
	} else {
		assert err.msg().contains('cannot submit while a compute pass is recording')
	}
}

fn test_submit_propagates_backend_error() ! {
	mut rec := new_recording_backend([])
	rec.set_submit_error('recording backend refused the submit')
	mut device := new_device(rec)
	program := device.program(runtime_program_metadata())!
	pipeline := device.pipeline(program, 'main')!
	buffer := device.buffer(16, .storage)!
	mut cb := device.command_buffer()
	cb.begin_compute_pass()!
	cb.set_pipeline(pipeline)!
	cb.bind_buffer('values', buffer)!
	cb.dispatch([u32(1), 1, 1])!
	cb.end_compute_pass()!
	if _ := device.submit(mut cb) {
		assert false, 'a backend submit error was swallowed'
	} else {
		assert err.msg().contains('recording backend refused the submit')
	}
	assert rec.submissions().len == 0
}
