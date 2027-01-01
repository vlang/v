module job

import compute

// TestResolverState is the call log shared by every copy of TestResolver.
// A JobDevice owns a copy of its resolver argument, so the state is shared
// to let a test see the calls made through the device.
struct TestResolverState {
mut:
	calls    int
	kinds    []string
	payloads [][]u8
}

// TestResolver is a Resolver that records each request and returns the
// `extra` buffer data the software backend's host-feedback pass asks for.
struct TestResolver {
	state shared TestResolverState
}

// new_test_resolver returns a resolver whose state a test can inspect.
fn new_test_resolver() TestResolver {
	return TestResolver{
		state: TestResolverState{}
	}
}

// resolve records the request and returns the `extra` buffer contents.
fn (r TestResolver) resolve(kind string, payload []u8) !JobInput {
	lock r.state {
		r.state.calls++
		r.state.kinds << kind
		r.state.payloads << payload.clone()
	}
	return JobInput{
		buffers: {
			'extra': [u8(9), 8, 7, 6]
		}
	}
}

// resolver_call_count returns how many times the resolver was called.
fn resolver_call_count(resolver TestResolver) int {
	mut calls := 0
	rlock resolver.state {
		calls = resolver.state.calls
	}
	return calls
}

fn device_job_metadata_fixture() JobMetadata {
	return JobMetadata{
		schema_version: job_metadata_schema_version
		name:           'feedback_job'
		buffers:        [
			BufferSpec{
				name:  'input'
				size:  4
				usage: compute.BufferUsage.storage
			},
			BufferSpec{
				name:  'extra'
				size:  4
				usage: compute.BufferUsage.storage
			},
		]
		passes:         [
			PassDesc{
				name:                  'first'
				entry:                 'first_entry'
				bindings:              [
					BindingDesc{
						buffer: 'input'
						offset: 0
						size:   4
						access: 'read'
					},
				]
				threads:               [
					u32(1),
					1,
					1,
				]
				required_capabilities: []
			},
			PassDesc{
				name:                  'second'
				entry:                 'second_entry'
				bindings:              [
					BindingDesc{
						buffer: 'input'
						offset: 0
						size:   4
						access: 'read'
					},
					BindingDesc{
						buffer: 'extra'
						offset: 0
						size:   4
						access: 'readWrite'
					},
				]
				threads:               [
					u32(1),
					1,
					1,
				]
				required_capabilities: ['host_feedback']
			},
		]
	}
}

fn test_device_supports_software_capabilities() {
	device := new_job_device(new_software_job_backend())
	assert device.supports(.multi_pass)
	assert device.supports(.host_feedback)
	info := device.info()
	assert info.name == 'software'
	assert info.backend == 'software'
	assert compute.Capability.host_memory in info.capabilities
}

fn test_device_run_two_pass_job_with_host_feedback() ! {
	mut device := new_job_device(new_software_job_backend())
	resolver := new_test_resolver()
	result := device.run(device_job_metadata_fixture(), {
		'input': [u8(1), 2, 3, 4]
	}, resolver)!
	assert resolver_call_count(resolver) == 1
	assert result.buffers['input'] == [u8(1), 2, 3, 4]
	assert result.buffers['extra'] == [u8(9), 8, 7, 6]
}

fn test_device_run_rejects_bad_metadata() {
	mut device := new_job_device(new_software_job_backend())
	mut meta := device_job_metadata_fixture()
	meta.schema_version = job_metadata_schema_version + 1
	resolver := new_test_resolver()
	if _ := device.run(meta, {}, resolver) {
		assert false, 'run accepted metadata with a bad schema version'
	}
	assert resolver_call_count(resolver) == 0
}

fn test_device_run_without_host_feedback_does_not_call_resolver() ! {
	mut device := new_job_device(new_software_job_backend())
	mut meta := device_job_metadata_fixture()
	meta.passes[1].required_capabilities = []
	resolver := new_test_resolver()
	result := device.run(meta, {
		'input': [u8(1), 2, 3, 4]
	}, resolver)!
	assert resolver_call_count(resolver) == 0
	assert result.buffers['input'] == [u8(1), 2, 3, 4]
	assert result.buffers['extra'] == []u8{len: 4}
}
