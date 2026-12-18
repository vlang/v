module compute

fn software_metadata_fixture() ProgramMetadata {
	return ProgramMetadata{
		schema_version: metadata_schema_version
		source:         SourceInfo{
			language: 'slang'
			compiler: 'slangc'
		}
		targets:        [
			TargetInfo{
				format:        'spirv'
				artifact_path: 'spirv/main.spv'
			},
		]
		entry_points:   [
			EntryPointInfo{
				name:           'main'
				stage:          'compute'
				workgroup_size: [u32(64), 1, 1]
				resources:      [
					ResourceInfo{
						name:         'values'
						kind:         'storage_buffer'
						access:       'readWrite'
						minimum_size: 16
					},
				]
			},
		]
	}
}

fn test_software_info_capabilities() {
	backend := new_software_backend()
	info := backend.info()
	assert info.name == 'host memory'
	assert info.backend == 'software'
	assert Capability.host_memory in info.capabilities
	assert Capability.execute !in info.capabilities
	device := new_device(backend)
	assert device.supports(Capability.host_memory)
	assert device.supports(Capability.execute) == false
}

fn test_software_buffer_upload_download_round_trip() ! {
	mut device := new_device(new_software_backend())
	mut buffer := device.buffer(8, BufferUsage.storage)!
	buffer.upload([u8(1), 2, 3, 4])!
	downloaded := buffer.download()!
	assert downloaded == [u8(1), 2, 3, 4, 0, 0, 0, 0]
	// The download is a copy: mutating it must not touch backend memory.
	mut mutated := downloaded.clone()
	mutated[0] = 99
	again := buffer.download()!
	assert again[0] == u8(1)
	mut message := ''
	buffer.upload([]u8{len: 9}) or { message = err.msg() }
	assert message.contains('exceeds buffer size 8')
	buffer.free()
}

fn test_software_buffer_unaligned_offsets() ! {
	mut backend := new_software_backend()
	id := backend.create_buffer(6, BufferUsage.staging)!
	backend.write_buffer(id, 2, [u8(10), 11, 12])!
	first := backend.read_buffer(id, 1, 4)!
	assert first == [u8(0), 10, 11, 12]
	second := backend.read_buffer(id, 4, 2)!
	assert second == [u8(12), 0]
}

struct SoftwareWriteCase {
	offset int
	size   int
	want   string
}

fn test_software_buffer_write_range_errors() ! {
	mut backend := new_software_backend()
	id := backend.create_buffer(4, BufferUsage.storage)!
	cases := [
		SoftwareWriteCase{
			offset: 2
			size:   3
			want:   'write of 3 bytes at offset 2 exceeds buffer size 4'
		},
		SoftwareWriteCase{
			offset: 5
			size:   0
			want:   'write of 0 bytes at offset 5 exceeds buffer size 4'
		},
		SoftwareWriteCase{
			offset: -1
			size:   1
			want:   'write offset -1 is negative'
		},
	]
	for c in cases {
		mut message := ''
		backend.write_buffer(id, c.offset, []u8{len: c.size}) or { message = err.msg() }
		assert message.contains(c.want), 'offset ${c.offset} size ${c.size}: "${message}"'
	}
}

struct SoftwareReadCase {
	offset int
	size   int
	want   string
}

fn test_software_buffer_read_range_errors() ! {
	mut backend := new_software_backend()
	id := backend.create_buffer(4, BufferUsage.storage)!
	cases := [
		SoftwareReadCase{
			offset: 0
			size:   5
			want:   'read of 5 bytes at offset 0 exceeds buffer size 4'
		},
		SoftwareReadCase{
			offset: 3
			size:   2
			want:   'read of 2 bytes at offset 3 exceeds buffer size 4'
		},
		SoftwareReadCase{
			offset: -1
			size:   1
			want:   'read offset -1 is negative'
		},
		SoftwareReadCase{
			offset: 0
			size:   -1
			want:   'read size -1 is negative'
		},
	]
	for c in cases {
		if _ := backend.read_buffer(id, c.offset, c.size) {
			assert false, 'read ${c.offset}/${c.size} was accepted'
		} else {
			assert err.msg().contains(c.want), 'read ${c.offset}/${c.size}: "${err.msg()}"'
		}
	}
}

fn test_software_unknown_buffer_ids() {
	mut backend := new_software_backend()
	if _ := backend.read_buffer(99, 0, 1) {
		assert false, 'unknown buffer id was accepted'
	} else {
		assert err.msg().contains('unknown buffer id 99')
	}
	mut message := ''
	backend.write_buffer(99, 0, [u8(1)]) or { message = err.msg() }
	assert message.contains('unknown buffer id 99')
	message = ''
	backend.destroy_buffer(99) or { message = err.msg() }
	assert message.contains('unknown buffer id 99')
}

fn test_software_buffer_destroy_then_use() ! {
	mut backend := new_software_backend()
	id := backend.create_buffer(4, BufferUsage.storage)!
	backend.destroy_buffer(id)!
	if _ := backend.read_buffer(id, 0, 1) {
		assert false, 'destroyed buffer was readable'
	} else {
		assert err.msg().contains('unknown buffer id ${id}')
	}
	mut message := ''
	backend.write_buffer(id, 0, [u8(1)]) or { message = err.msg() }
	assert message.contains('unknown buffer id ${id}')
	message = ''
	backend.destroy_buffer(id) or { message = err.msg() }
	assert message.contains('unknown buffer id ${id}')
}

fn test_software_register_program_and_pipeline() ! {
	mut backend := new_software_backend()
	program_id := backend.register_program(software_metadata_fixture())!
	pipeline_id := backend.register_pipeline(program_id, 'main')!
	assert pipeline_id != program_id
	if _ := backend.register_pipeline(program_id, 'missing') {
		assert false, 'unknown entry point was accepted'
	} else {
		assert err.msg().contains('no entry point missing')
	}
}

fn test_software_pipeline_rejects_unknown_program() {
	mut backend := new_software_backend()
	if _ := backend.register_pipeline(99, 'main') {
		assert false, 'unknown program id was accepted'
	} else {
		assert err.msg().contains('unknown program id 99')
	}
}

fn test_software_destroy_program_and_pipeline() ! {
	mut backend := new_software_backend()
	program_id := backend.register_program(software_metadata_fixture())!
	pipeline_id := backend.register_pipeline(program_id, 'main')!
	backend.destroy_pipeline(pipeline_id)!
	backend.destroy_program(program_id)!
	mut message := ''
	backend.destroy_pipeline(pipeline_id) or { message = err.msg() }
	assert message.contains('unknown pipeline id')
	message = ''
	backend.destroy_program(program_id) or { message = err.msg() }
	assert message.contains('unknown program id')
}

fn test_software_submit_commands_and_wait() ! {
	mut backend := new_software_backend()
	event_id := backend.submit([
		Command{
			kind: .begin_pass
		},
		Command{
			kind:      .bind_buffer
			buffer_id: 1
			binding:   'values'
		},
		Command{
			kind: .end_pass
		},
	])!
	assert event_id > 0
	backend.wait_event(event_id)!
	mut message := ''
	backend.wait_event(999) or { message = err.msg() }
	assert message.contains('unknown event id 999')
}

fn test_software_submit_rejects_dispatch() {
	mut backend := new_software_backend()
	if _ := backend.submit([
		Command{
			kind: .begin_pass
		},
		Command{
			kind:       .dispatch
			workgroups: [u32(1), 1, 1]
		},
		Command{
			kind: .end_pass
		},
	]) {
		assert false, 'dispatch was accepted by the software backend'
	} else {
		assert err.msg().contains('cannot execute shaders')
		assert err.msg().contains('no execute-capable backend is configured')
	}
}

fn test_software_device_submit_begin_end() ! {
	mut device := new_device(new_software_backend())
	mut commands := device.command_buffer()
	commands.begin_compute_pass()!
	commands.end_compute_pass()!
	mut event := device.submit(mut commands)!
	event.wait()!
}

fn test_software_device_rejects_dispatch() ! {
	mut device := new_device(new_software_backend())
	mut program := device.program(software_metadata_fixture())!
	mut pipeline := device.pipeline(program, 'main')!
	mut buffer := device.buffer(16, BufferUsage.storage)!
	mut commands := device.command_buffer()
	commands.begin_compute_pass()!
	commands.set_pipeline(pipeline)!
	commands.bind_buffer('values', buffer)!
	commands.dispatch([u32(1), 1, 1])!
	commands.end_compute_pass()!
	if _ := device.submit(mut commands) {
		assert false, 'dispatch was accepted by the software backend'
	} else {
		assert err.msg().contains('cannot execute shaders')
	}
	pipeline.free()
	program.free()
	buffer.free()
}
