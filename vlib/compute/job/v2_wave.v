module job

import sync

// WaveOutcome is the result of launching one pass within a DAG wave.
struct WaveOutcome {
	index int
	step  JobStep
}

// run_wave_pass performs the optional pre-pass hook outside the device lock
// so independent passes can overlap, then serializes backend calls under the
// lock. Backend fences are honored before launching a dependent pass.
fn run_wave_pass(backend JobBackendV2, meta JobMetadataV2, res V2Resources,
	index int, bindings []PassBinding, mu &sync.Mutex, out chan WaveOutcome) {
	mut b := backend
	pass := meta.passes[index]
	b.pre_pass(index) or {
		out <- WaveOutcome{ index: index, step: JobStep{ kind: .failed, message: err.msg() } }
		return
	}
	mu.lock()
	for dep in pass.depends_on {
		b.wait_fence(dep) or {
			mu.unlock()
			out <- WaveOutcome{ index: index, step: JobStep{ kind: .failed, message: err.msg() } }
			return
		}
	}
	step := b.launch_pass(res.job_id, index, bindings, pass.threads) or {
		mu.unlock()
		out <- WaveOutcome{ index: index, step: JobStep{ kind: .failed, message: err.msg() } }
		return
	}
	if step.kind == .done {
		b.set_fence(pass.name) or {
			mu.unlock()
			out <- WaveOutcome{ index: index, step: JobStep{ kind: .failed, message: err.msg() } }
			return
		}
	}
	mu.unlock()
	out <- WaveOutcome{ index: index, step: step }
}

// execute_v2_passes schedules passes in dependency waves. All ready passes
// in a wave run concurrently; their `.need_input` requests are gathered into
// one priority-ordered batch and resolved with a single host callback before
// the next wave launches the paused passes.
fn execute_v2_passes(backend JobBackendV2, meta JobMetadataV2, res V2Resources,
	resolver ?Resolver, ring_offsets map[string]int, future &JobFuture) !JobResultV2 {
	mut bindings_by_pass := [][]PassBinding{len: meta.passes.len}
	for i, pass in meta.passes {
		mut bindings := []PassBinding{}
		for binding_index, binding in pass.bindings {
			binding_id := res.buffer_ids[binding.buffer] or {
				return error('job ${meta.name}: pass ${pass.name} binds unknown buffer ${binding.buffer}')
			}
			bindings << PassBinding{
				buffer_id: binding_id
				index:     binding_index
			}
		}
		bindings_by_pass[i] = bindings
	}
	mut done := []bool{len: meta.passes.len}
	mut resumes := []int{len: meta.passes.len}
	mut done_count := 0
	mu := sync.new_mutex()
	for done_count < meta.passes.len {
		wave := meta.ready_after(done)
		if wave.len == 0 {
			return error('job ${meta.name}: dependency cycle left ${meta.passes.len - done_count} passes unfinished')
		}
		mut outcomes := chan WaveOutcome{cap: wave.len}
		for i in wave {
			go run_wave_pass(backend, meta, res, i, bindings_by_pass[i], mu, outcomes)
		}
		mut requests := []HostRequestV2{}
		for _ in 0 .. wave.len {
			outcome := <-outcomes
			pass := meta.passes[outcome.index]
			match outcome.step.kind {
				.done {
					done[outcome.index] = true
					done_count++
					future.fences[outcome.index].done.try_push(true)
				}
				.failed {
					return error(outcome.step.message)
				}
				.need_input {
					resumes[outcome.index]++
					if resumes[outcome.index] > 1024 {
						return error('job ${meta.name}: pass ${pass.name} exceeded 1024 host-feedback resumes')
					}
					requests << HostRequestV2{
						kind:         outcome.step.request.kind
						payload:      outcome.step.request.payload
						priority:     pass.priority
						prefetch:     pass.prefetch
						needed_after: pass.name
					}
				}
			}
		}
		if requests.len > 0 {
			input := resolve_v2_batch(resolver, sort_requests_by_priority(requests))!
			apply_v2_input(backend, meta, res, input, ring_offsets, mu)!
		}
	}
	return read_v2_results(backend, meta, res)!
}

fn apply_v2_input(backend JobBackendV2, meta JobMetadataV2, res V2Resources,
	input JobInputV2, ring_offsets map[string]int, mu &sync.Mutex) ! {
	mut b := backend
	mu.lock()
	defer {
		mu.unlock()
	}
	for name, data in input.buffers {
		id := res.buffer_ids[name] or {
			return error('job ${meta.name}: resolver supplied unknown buffer ${name}')
		}
		b.write_buffer(id, 0, data)!
	}
	for name, data in input.textures {
		id := res.texture_ids[name] or {
			return error('job ${meta.name}: resolver supplied unknown texture ${name}')
		}
		b.write_texture(id, 0, data)!
	}
	for name, data in input.uniforms {
		if name !in meta.uniform_names() {
			return error('job ${meta.name}: resolver supplied unknown uniform ${name}')
		}
		b.set_uniform(name, data)!
	}
	for item in input.prefetch {
		if item.name in res.buffer_ids {
			offset := ring_offsets[item.name] + item.offset
			b.write_buffer(res.buffer_ids[item.name], offset, item.data)!
		} else if item.name in res.texture_ids {
			b.write_texture(res.texture_ids[item.name], item.offset, item.data)!
		} else {
			return error('job ${meta.name}: prefetch names unknown resource ${item.name}')
		}
	}
}

fn (m JobMetadataV2) uniform_names() []string {
	mut names := []string{cap: m.uniforms.len}
	for u in m.uniforms {
		names << u.name
	}
	return names
}

fn resolve_v2_batch(resolver ?Resolver, requests []HostRequestV2) !JobInputV2 {
	r := resolver or { return error('job: host feedback request requires a resolver') }
	if r is BatchResolver {
		return r.resolve_batch(requests)!
	}
	mut combined := JobInputV2{
		buffers:  map[string][]u8{}
		textures: map[string][]u8{}
		uniforms: map[string][]u8{}
	}
	for request in requests {
		input := resolve_v2_request(r, request)!
		for name, data in input.buffers {
			combined.buffers[name] = data
		}
		for name, data in input.textures {
			combined.textures[name] = data
		}
		for name, data in input.uniforms {
			combined.uniforms[name] = data
		}
		combined.prefetch << input.prefetch
	}
	return combined
}

fn resolve_v2_request(resolver Resolver, request HostRequestV2) !JobInputV2 {
	if resolver is BatchResolver {
		return resolver.resolve_batch([request])!
	}
	if resolver is ResolverV2 {
		return resolver.resolve_with_hint(request)!
	}
	input := resolver.resolve(request.kind, request.payload)!
	return JobInputV2{
		buffers: input.buffers
	}
}
