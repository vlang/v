module job

import time

// test_resources_and_validation covers Phase A resource descriptors,
// schema v1/v2 conversion, and validation of resource bindings.
fn test_resources_and_validation() ! {
	assert TextureFormat.rgba8_unorm.byte_size() == 4
	assert TextureFormat.rgba32_float.byte_size() == 16
	tex := TextureSpec{
		name:   'atlas'
		format: .rgba8_unorm
		width:  8
		height: 4
		usage:  'sampled'
	}
	assert tex.byte_size()! == 128
	assert tex.bytes_per_row() == 32
	bad := TextureSpec{ name: 'bad', format: .rgba8_unorm, width: 0, height: 4, usage: 'sampled' }
	if _ := bad.byte_size() {
		assert false
	}

	v1 := JobMetadata{
		schema_version: job_metadata_schema_version
		name:           'v1job'
		buffers:        [BufferSpec{ name: 'out', size: 16, usage: .storage }]
		passes:         [PassDesc{ name: 'p', entry: 'main', threads: [1] }]
	}
	v2 := JobMetadataV2.from_v1(v1)
	assert v2.schema_version == job_metadata_v2_schema_version
	back := v2.to_v1()!
	assert back.name == 'v1job'
	assert back.passes[0].entry == 'main'

	mut full := v2
	full.textures = [tex]
	if _ := full.to_v1() {
		assert false
	}

	full.samplers = [SamplerSpec{ name: 's', filter: .linear, address: .clamp_to_edge, normalized: true }]
	full.uniforms = [UniformSpec{ name: 'u', size: 8 }]
	full.passes[0].resources = [ResourceBinding{ name: 'atlas', kind: .texture, index: 0 }]
	validate_job_metadata_v2(full)!
	full.passes[0].resources << ResourceBinding{ name: 'missing', kind: .sampler, index: 1 }
	if _ := validate_job_metadata_v2(full) {
		assert false
	}
}

// test_async_future_and_fences covers Phase B: run_async returns before a
// delayed pass completes, and pass fences release in DAG order.
fn test_async_future_and_fences() ! {
	mut backend := new_software_job_backend_v2()
	backend.pass_delay_ms = 60
	mut device := new_job_device_v2(backend)
	meta := text_dag_metadata('async_dag', 2)
	start := time.now()
	fut := device.run_async(meta, map[string][]u8{}, NullResolver{})!
	elapsed := time.since(start).milliseconds()
	assert elapsed < 50, 'run_async blocked for ${elapsed} ms'
	fut.wait_pass(0)!
	assert !fut.is_ready()
	result := fut.wait()!
	assert result.buffers['out'].len == 8
	for fence in fut.fences {
		assert fence.name != ''
	}
}

// test_streaming_session covers Phase C: ring slots, partial slices and
// reused allocations across frames without re-validating metadata.
fn test_streaming_session() ! {
	assert slot_offset(0, 3, 8) == 0
	assert slot_offset(1, 3, 8) == 8
	assert slot_offset(2, 3, 8) == 16
	assert slot_offset(3, 3, 8) == 0
	assert slot_offset(3, 1, 8) == 0

	mut backend := new_software_job_backend_v2()
	mut device := new_job_device_v2(backend)
	meta := JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           'streamed'
		buffers:        [
			BufferSpec{ name: 'ring', size: 24, usage: .storage },
			BufferSpec{ name: 'out', size: 4, usage: .storage },
		]
		streams:        [StreamSpec{
			buffer:          'ring'
			ring_slots:      3
			stride:          8
			partial_updates: true
			dynamic:         true
		}]
		passes:         [PassDescV2{
			name:     'consume'
			entry:    'consume'
			bindings: [BindingDesc{ buffer: 'ring', offset: 0, size: 24, access: 'read' }]
			threads:  [8]
		}]
	}
	mut session := device.begin_session(meta)!
	first := [u8(11), 12]
	f1 := device.submit_frame(mut session, FrameInput{
		slices: [BufferSlice{ buffer: 'ring', offset: 2, data: first }]
	}, NullResolver{})!
	res1 := f1.wait()!
	assert res1.buffers['ring'][2] == 11
	assert res1.buffers['ring'][3] == 12
	f2 := device.submit_frame(mut session, FrameInput{
		slices: [BufferSlice{ buffer: 'ring', offset: 2, data: [u8(21), 22] }]
	}, NullResolver{})!
	res2 := f2.wait()!
	assert res2.buffers['ring'][2] == 11
	assert res2.buffers['ring'][3] == 12
	assert res2.buffers['ring'][10] == 21
	assert res2.buffers['ring'][11] == 22
	device.end_session(mut session)!
}

// test_batch_feedback covers Phase D: priority ordering, batched host input,
// hint delivery and prefetch writes.
fn test_batch_feedback() ! {
	requests := [
		HostRequestV2{ kind: 'low', priority: 1 },
		HostRequestV2{ kind: 'high', priority: 3 },
		HostRequestV2{ kind: 'normal', priority: 2 },
		HostRequestV2{ kind: 'default', priority: 0 },
	]
	ordered := sort_requests_by_priority(requests)
	assert ordered[0].kind == 'high'
	assert ordered[1].kind == 'normal'
	assert ordered[2].kind == 'low'
	assert ordered[3].kind == 'default'

	wave := JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           'wave'
		passes:         [
			PassDescV2{ name: 'low', priority: 1 },
			PassDescV2{ name: 'high', priority: 3, prefetch: ['a', 'b'] },
		]
	}
	steps := [
		JobStep{ kind: .need_input, request: HostRequest{ kind: 'first' } },
		JobStep{ kind: .need_input, request: HostRequest{ kind: 'second' } },
	]
	collected := collect_v2_requests(wave, [0, 1], steps)
	assert collected.len == 2
	assert collected[0].kind == 'second'
	assert collected[0].priority == 3
	assert collected[0].prefetch == ['a', 'b']
	assert collected[1].kind == 'first'

	mut backend := new_software_job_backend_v2()
	mut device := new_job_device_v2(backend)
	meta := JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           'feedback'
		buffers:        [
			BufferSpec{ name: 'state', size: 4, usage: .storage },
			BufferSpec{ name: 'cache', size: 4, usage: .storage },
		]
		passes:         [PassDescV2{
			name:                  'solve'
			entry:                 'solve'
			bindings:              [BindingDesc{ buffer: 'state', offset: 0, size: 4, access: 'readWrite' }]
			required_capabilities: ['host_feedback']
			threads:               [1]
			priority:              3
			prefetch:              ['cache']
		}]
	}
	resolver := BatchFeedbackResolver{ state: BatchFeedbackState{} }
	result := device.run(meta, map[string][]u8{}, resolver)!
	assert result.buffers['state'] == [u8(7), 7, 7, 7]
	assert result.buffers['cache'] == [u8(9), 9, 9, 9]
	rlock resolver.state {
		assert resolver.state.seen_requests.len == 1
		assert resolver.state.seen_requests[0].priority == 3
		assert resolver.state.seen_requests[0].prefetch == ['cache']
		assert resolver.state.seen_requests[0].needed_after == 'solve'
	}
}

struct BatchFeedbackResolver {
	state shared BatchFeedbackState
}

struct BatchFeedbackState {
mut:
	seen_requests []HostRequestV2
}

fn (r BatchFeedbackResolver) resolve(kind string, payload []u8) !JobInput {
	lock r.state {
		r.state.seen_requests << HostRequestV2{ kind: kind, payload: payload }
	}
	return JobInput{
		buffers: {
			'state': [u8(7), 7, 7, 7]
		}
	}
}

fn (r BatchFeedbackResolver) resolve_batch(requests []HostRequestV2) !JobInputV2 {
	lock r.state {
		r.state.seen_requests << requests
	}
	return JobInputV2{
		buffers:  {
			'state': [u8(7), 7, 7, 7]
		}
		prefetch: [PrefetchEntry{ name: 'cache', offset: 0, data: [u8(9), 9, 9, 9] }]
	}
}

// test_hint_resolver covers ResolverV2 priority/prefetch hint delivery.
fn test_hint_resolver() ! {
	mut backend := new_software_job_backend_v2()
	mut device := new_job_device_v2(backend)
	meta := JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           'hinted'
		buffers:        [BufferSpec{ name: 'slot', size: 4, usage: .storage }]
		passes:         [PassDescV2{
			name:                  'work'
			entry:                 'work'
			bindings:              [BindingDesc{ buffer: 'slot', offset: 0, size: 4, access: 'write' }]
			required_capabilities: ['host_feedback']
			threads:               [1]
			priority:              2
			prefetch:              ['slot']
		}]
	}
	resolver := HintResolver{ state: HintState{} }
	result := device.run(meta, map[string][]u8{}, resolver)!
	assert result.buffers['slot'] == [u8(3), 3, 3, 3]
	rlock resolver.state {
		assert resolver.state.kind == 'feedback'
		assert resolver.state.priority == 2
		assert resolver.state.prefetch == ['slot']
		assert resolver.state.needed_after == 'work'
	}
}

struct HintState {
mut:
	kind         string
	priority     int
	prefetch     []string
	needed_after string
}

struct HintResolver {
	state shared HintState
}

fn (r HintResolver) resolve(kind string, payload []u8) !JobInput {
	return NullResolver{}.resolve(kind, payload)
}

fn (r HintResolver) resolve_with_hint(request HostRequestV2) !JobInputV2 {
	lock r.state {
		r.state.kind = request.kind
		r.state.priority = request.priority
		r.state.prefetch = request.prefetch.clone()
		r.state.needed_after = request.needed_after
	}
	return JobInputV2{
		buffers: {
			'slot': [u8(3), 3, 3, 3]
		}
	}
}

// test_failure_after_completed_fence ensures a later pass failure does not
// deadlock trying to signal an already-completed pass fence.
fn test_failure_after_completed_fence() ! {
	mut backend := &FailSecondPassBackend{
		SoftwareJobBackendV2: *new_software_job_backend_v2()
	}
	mut device := new_job_device_v2(backend)
	meta := text_dag_metadata('fail_second', 2)
	fut := device.run_async(meta, map[string][]u8{}, NullResolver{})!
	if _ := fut.wait() {
		assert false, 'expected failure from second pass'
	}
	// A failure must release every remaining pass fence, not block on
	// already-completed ones.
	fut.wait_pass(2)!
}

struct FailSecondPassBackend {
	SoftwareJobBackendV2
}

fn (mut b FailSecondPassBackend) launch_pass(job_id int, pass_index int,
	bindings []PassBinding, threads []u32) !JobStep {
	if pass_index == 1 {
		return JobStep{ kind: .failed, message: 'second pass failed' }
	}
	return b.SoftwareJobBackendV2.launch_pass(job_id, pass_index, bindings, threads)
}

// test_nil_resolver_and_oversized_buffer check defensive validation of
// host feedback and host-addressable buffer sizes.
fn test_nil_resolver_and_oversized_buffer() ! {
	mut backend := new_software_job_backend_v2()
	mut device := new_job_device_v2(backend)
	meta := JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           'nil_resolver'
		buffers:        [BufferSpec{ name: 'state', size: 4, usage: .storage }]
		passes:         [PassDescV2{
			name:                  'work'
			entry:                 'work'
			bindings:              [BindingDesc{ buffer: 'state', offset: 0, size: 4, access: 'readWrite' }]
			required_capabilities: ['host_feedback']
			threads:               [1]
		}]
	}
	fut := device.run_async(meta, map[string][]u8{}, none)!
	if _ := fut.wait() {
		assert false, 'expected nil resolver to fail cleanly'
	}
	mut huge := meta
	huge.passes[0].required_capabilities = []
	huge.buffers[0].size = u64(max_int) + 1
	if _ := device.run_async(huge, map[string][]u8{}, NullResolver{}) {
		assert false, 'expected oversized buffer to be rejected'
	}
}

// test_parallel_dag_waves verifies that independent ready passes run
// concurrently instead of sequentially.
fn test_parallel_dag_waves() ! {
	mut backend := new_software_job_backend_v2()
	backend.pass_delay_ms = 80
	mut device := new_job_device_v2(backend)
	meta := JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           'parallel'
		buffers:        [BufferSpec{ name: 'out', size: 8, usage: .storage }]
		passes:         [
			PassDescV2{
				name:     'left'
				entry:    'left'
				bindings: [BindingDesc{ buffer: 'out', offset: 0, size: 8, access: 'write' }]
				threads:  [1]
			},
			PassDescV2{
				name:     'right'
				entry:    'right'
				bindings: [BindingDesc{ buffer: 'out', offset: 0, size: 8, access: 'write' }]
				threads:  [1]
			},
		]
	}
	start := time.now()
	result := device.run(meta, map[string][]u8{}, none)!
	elapsed := time.since(start).milliseconds()
	assert result.buffers['out'].len == 8
	assert elapsed < 140, 'independent passes ran sequentially (${elapsed} ms)'
}

// test_batched_feedback_wave verifies that two independent paused passes
// produce a single priority-ordered resolve_batch call.
fn test_batched_feedback_wave() ! {
	mut backend := new_software_job_backend_v2()
	mut device := new_job_device_v2(backend)
	paused_pass := fn (name string, priority int, buffer string) PassDescV2 {
		return PassDescV2{
			name:                  name
			entry:                 name
			bindings:              [BindingDesc{ buffer: buffer, offset: 0, size: 4, access: 'write' }]
			required_capabilities: ['host_feedback']
			threads:               [1]
			priority:              priority
		}
	}
	meta := JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           'wave_feedback'
		buffers:        [
			BufferSpec{ name: 'low_buf', size: 4, usage: .storage },
			BufferSpec{ name: 'high_buf', size: 4, usage: .storage },
		]
		passes:         [
			paused_pass('low', 1, 'low_buf'),
			paused_pass('high', 3, 'high_buf'),
		]
	}
	resolver := WaveBatchResolver{ state: WaveBatchState{} }
	result := device.run(meta, map[string][]u8{}, resolver)!
	assert result.buffers['low_buf'] == [u8(1), 1, 1, 1]
	assert result.buffers['high_buf'] == [u8(3), 3, 3, 3]
	rlock resolver.state {
		assert resolver.state.calls == 1
		assert resolver.state.kinds == ['feedback', 'feedback']
		assert resolver.state.priorities == [3, 1]
	}
}

struct WaveBatchState {
mut:
	calls      int
	kinds      []string
	priorities []int
}

struct WaveBatchResolver {
	state shared WaveBatchState
}

fn (r WaveBatchResolver) resolve(kind string, payload []u8) !JobInput {
	return NullResolver{}.resolve(kind, payload)
}

fn (r WaveBatchResolver) resolve_batch(requests []HostRequestV2) !JobInputV2 {
	lock r.state {
		r.state.calls++
		for request in requests {
			r.state.kinds << request.kind
			r.state.priorities << request.priority
		}
	}
	return JobInputV2{
		buffers: {
			'low_buf':  [u8(1), 1, 1, 1]
			'high_buf': [u8(3), 3, 3, 3]
		}
	}
}

// test_graph_topology covers Phase F DAG ordering, readiness frontier,
// cycle detection and backend fence enforcement.
fn test_graph_topology() ! {
	meta := text_dag_metadata('dag', 2)
	order := topological_pass_order(meta)!
	assert order.len == 3
	assert meta.passes[order[0]].name == 'first'
	assert meta.passes[order[2]].name == 'third'
	mut finished := []bool{len: meta.passes.len}
	assert meta.ready_after(finished) == [0]
	finished[order[0]] = true
	assert meta.ready_after(finished) == [1]
	finished[order[1]] = true
	assert meta.ready_after(finished) == [2]

	mut cyclic := meta
	cyclic.passes[0].depends_on = ['third']
	if _ := topological_pass_order(cyclic) {
		assert false
	}
}

fn text_dag_metadata(name string, size int) JobMetadataV2 {
	bytes := size * 4
	return JobMetadataV2{
		schema_version: job_metadata_v2_schema_version
		name:           name
		buffers:        [BufferSpec{ name: 'out', size: u64(bytes), usage: .storage }]
		passes:         [
			PassDescV2{
				name:     'first'
				entry:    'first'
				bindings: [BindingDesc{ buffer: 'out', offset: 0, size: u64(bytes), access: 'write' }]
				threads:  [u32(size)]
			},
			PassDescV2{
				name:       'second'
				entry:      'second'
				bindings:   [BindingDesc{ buffer: 'out', offset: 0, size: u64(bytes), access: 'readWrite' }]
				threads:    [u32(size)]
				depends_on: ['first']
			},
			PassDescV2{
				name:       'third'
				entry:      'third'
				bindings:   [BindingDesc{ buffer: 'out', offset: 0, size: u64(bytes), access: 'readWrite' }]
				threads:    [u32(size)]
				depends_on: ['second']
			},
		]
	}
}
