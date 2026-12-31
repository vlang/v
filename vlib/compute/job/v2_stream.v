module job

// BufferSlice uploads `data` at `offset` within a declared buffer without
// re-uploading the entire buffer or re-validating the job metadata.
pub struct BufferSlice {
pub mut:
	buffer string
	offset int
	data   []u8
}

// FrameInput carries the changed resources of one frame. Full buffer/texture
// maps are optional; `slices` enables streaming partial updates.
pub struct FrameInput {
pub mut:
	buffers  map[string][]u8
	textures map[string][]u8
	slices   []BufferSlice
}

// JobSession keeps backend allocations alive across frames so a streaming
// pipeline does not re-create or re-upload whole buffers every frame.
pub struct JobSession {
pub mut:
	meta      JobMetadataV2
	order     []int
	resources V2Resources
	frame     int
	fences    map[string]bool
}

// stream_for returns the streaming declaration for `buffer`, if any.
pub fn (m JobMetadataV2) stream_for(buffer string) ?StreamSpec {
	for stream in m.streams {
		if stream.buffer == buffer {
			return stream
		}
	}
	return none
}

// slot_offset computes the byte offset of `frame` in a ring buffer with
// `slots` slots and `stride` bytes per slot.
pub fn slot_offset(frame int, slots int, stride int) int {
	if slots <= 1 || stride <= 0 {
		return 0
	}
	return (frame % slots) * stride
}

fn (s JobSession) ring_slot(buffer string) int {
	stream := s.meta.stream_for(buffer) or { return 0 }
	return slot_offset(s.frame, stream.ring_slots, stream.stride)
}

// upload_frame writes only the changed slices and explicit full resources of
// `frame`, routing streaming buffers through their ring slot.
fn upload_frame(backend JobBackendV2, mut session JobSession, frame FrameInput) ! {
	mut b := backend
	for name, data in frame.buffers {
		id := session.resources.buffer_ids[name] or {
			return error('job ${session.meta.name}: frame names unknown buffer ${name}')
		}
		b.write_buffer(id, session.ring_slot(name), data)!
	}
	for name, data in frame.textures {
		id := session.resources.texture_ids[name] or {
			return error('job ${session.meta.name}: frame names unknown texture ${name}')
		}
		b.write_texture(id, 0, data)!
	}
	for slice in frame.slices {
		id := session.resources.buffer_ids[slice.buffer] or {
			return error('job ${session.meta.name}: slice names unknown buffer ${slice.buffer}')
		}
		if stream := session.meta.stream_for(slice.buffer) {
			if stream.partial_updates {
				base := session.ring_slot(slice.buffer)
				b.write_buffer(id, base + slice.offset, slice.data)!
				continue
			}
		}
		b.write_buffer(id, slice.offset, slice.data)!
	}
}
