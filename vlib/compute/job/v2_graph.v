module job

// topological_pass_order returns the pass indices of `meta.passes` in an
// order where every dependency is launched before the pass that needs it.
// Cycles and unknown dependencies are reported as errors.
pub fn topological_pass_order(meta JobMetadataV2) ![]int {
	mut names := map[string]int{}
	for i, pass in meta.passes {
		if pass.name in names {
			return error('job metadata ${meta.name}: duplicate pass ${pass.name}')
		}
		names[pass.name] = i
	}
	mut state := []u8{len: meta.passes.len}
	mut order := []int{cap: meta.passes.len}
	for start in 0 .. meta.passes.len {
		visit_pass(meta, start, mut state, mut order)!
	}
	return order
}

fn visit_pass(meta JobMetadataV2, index int, mut state []u8, mut order []int) ! {
	if state[index] == 2 {
		return
	}
	if state[index] == 1 {
		return error('job metadata ${meta.name}: dependency cycle involving pass ${meta.passes[index].name}')
	}
	state[index] = 1
	for dep in meta.passes[index].depends_on {
		dep_index := names_index(meta, dep) or {
			return error('job metadata ${meta.name}: pass ${meta.passes[index].name} ' +
				'depends on unknown pass ${dep}')
		}
		visit_pass(meta, dep_index, mut state, mut order)!
	}
	state[index] = 2
	order << index
}

fn names_index(meta JobMetadataV2, name string) ?int {
	for i, pass in meta.passes {
		if pass.name == name {
			return i
		}
	}
	return none
}

// ready_after returns the indices of passes whose dependencies are all
// contained in `finished`. It is the scheduling frontier of a job DAG.
pub fn (m JobMetadataV2) ready_after(finished []bool) []int {
	mut ready := []int{}
	for i, pass in m.passes {
		if finished[i] {
			continue
		}
		mut all_done := true
		for dep in pass.depends_on {
			dep_index := names_index(m, dep) or {
				all_done = false
				break
			}
			if !finished[dep_index] {
				all_done = false
				break
			}
		}
		if all_done {
			ready << i
		}
	}
	return ready
}

// JobFence is a synchronization point for one pass of a job.
pub struct JobFence {
pub mut:
	pass_index int
	name       string
	done       chan bool
}

// FutureState is shared between the async worker and the JobFuture handle.
struct FutureState {
pub mut:
	done   chan bool
	result JobResultV2
	err    string
}

// JobFuture is a handle to an in-flight v2 job. The host thread is never
// blocked by `run_async`; callers wait on the whole job or on individual
// pass fences.
pub struct JobFuture {
mut:
	state  &FutureState
	fences []JobFence
}

fn new_job_future(passes []PassDescV2) &JobFuture {
	mut fences := []JobFence{cap: passes.len}
	for i, pass in passes {
		fences << JobFence{
			pass_index: i
			name:       pass.name
			done:       chan bool{cap: 1}
		}
	}
	return &JobFuture{
		state:  &FutureState{
			done: chan bool{cap: 1}
		}
		fences: fences
	}
}

// is_ready reports whether the job has completed. It is advisory: use `wait`
// to collect the result.
pub fn (f JobFuture) is_ready() bool {
	return f.state.done.len > 0
}

// wait blocks until the job completes and returns its buffers and textures.
// Calling wait consumes the completion token; call it once per future.
pub fn (f JobFuture) wait() !JobResultV2 {
	_ := <-f.state.done
	if f.state.err != '' {
		return error(f.state.err)
	}
	return f.state.result
}

// wait_pass blocks until the pass at `index` has completed.
pub fn (f JobFuture) wait_pass(index int) ! {
	if index < 0 || index >= f.fences.len {
		return error('job future: pass index ${index} out of range')
	}
	_ := <-f.fences[index].done
}

// wait_fence blocks until the named pass has completed.
pub fn (f JobFuture) wait_fence(name string) ! {
	for fence in f.fences {
		if fence.name == name {
			_ := <-fence.done
			return
		}
	}
	return error('job future: unknown fence ${name}')
}

fn (mut f JobFuture) fail(message string) {
	f.state.err = message
	f.state.done <- true
	for fence in f.fences {
		// A pass that already completed may have an unread fence token;
		// blocking here would deadlock the worker on a later failure.
		fence.done.try_push(true)
	}
}

fn (mut f JobFuture) succeed(result JobResultV2) {
	f.state.result = result
	f.state.done <- true
}

// JobResultV2 holds host-readable buffer and texture data after a v2 job.
pub struct JobResultV2 {
pub mut:
	buffers  map[string][]u8
	textures map[string][]u8
}

// V2Resources are the backend handles allocated for one v2 job session.
struct V2Resources {
	job_id int
mut:
	buffer_ids  map[string]int
	texture_ids map[string]int
	sampler_ids map[string]int
}

fn allocate_v2_resources(backend JobBackendV2, meta JobMetadataV2,
	inputs map[string][]u8) !V2Resources {
	mut b := backend
	job_id := b.begin_job(meta.v1_view())!
	mut res := V2Resources{
		job_id:      job_id
		buffer_ids:  map[string]int{}
		texture_ids: map[string]int{}
		sampler_ids: map[string]int{}
	}
	mut ready := false
	defer {
		if !ready {
			release_v2_resources(backend, meta, res)
		}
	}
	for spec in meta.buffers {
		res.buffer_ids[spec.name] = b.create_buffer(int(spec.size), spec.usage)!
	}
	for spec in meta.textures {
		res.texture_ids[spec.name] = b.create_texture(spec)!
	}
	for spec in meta.samplers {
		res.sampler_ids[spec.name] = b.create_sampler(spec)!
	}
	for spec in meta.uniforms {
		if spec.name in inputs {
			b.set_uniform(spec.name, inputs[spec.name])!
		}
	}
	for spec in meta.buffers {
		if spec.name in inputs {
			b.write_buffer(res.buffer_ids[spec.name], 0, inputs[spec.name])!
		}
	}
	for spec in meta.textures {
		if spec.name in inputs {
			b.write_texture(res.texture_ids[spec.name], 0, inputs[spec.name])!
		}
	}
	ready = true
	return res
}

fn release_v2_resources(backend JobBackendV2, meta JobMetadataV2, res V2Resources) {
	mut b := backend
	b.end_job(res.job_id) or {}
	for spec in meta.samplers {
		b.destroy_sampler(res.sampler_ids[spec.name]) or {}
	}
	for spec in meta.textures {
		b.destroy_texture(res.texture_ids[spec.name]) or {}
	}
	for spec in meta.buffers {
		b.destroy_buffer(res.buffer_ids[spec.name]) or {}
	}
}

fn read_v2_results(backend JobBackendV2, meta JobMetadataV2, res V2Resources) !JobResultV2 {
	mut b := backend
	mut out := JobResultV2{
		buffers:  map[string][]u8{}
		textures: map[string][]u8{}
	}
	for spec in meta.buffers {
		out.buffers[spec.name] = b.read_buffer(res.buffer_ids[spec.name], 0, int(spec.size))!
	}
	for spec in meta.textures {
		size := spec.byte_size()!
		out.textures[spec.name] = b.read_texture(res.texture_ids[spec.name])!
		if out.textures[spec.name].len > size {
			out.textures[spec.name] = out.textures[spec.name][..size]
		}
	}
	return out
}

// execute_v2_passes runs passes in DAG order, including resource binding,
// backend fences, and host feedback (single or batched).
fn execute_v2_passes(backend JobBackendV2, meta JobMetadataV2, order []int,
	res V2Resources, resolver ?Resolver, ring_offsets map[string]int,
	future &JobFuture) !JobResultV2 {
	mut b := backend
	mut fut := *future
	for i in order {
		pass := meta.passes[i]
		for dep in pass.depends_on {
			b.wait_fence(dep) or {
				return error('job ${meta.name}: fence ${dep} failed: ${err.msg()}')
			}
		}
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
		mut resumes := 0
		for {
			step := b.launch_pass(res.job_id, i, bindings, pass.threads)!
			match step.kind {
				.done {
					break
				}
				.failed {
					return error(step.message)
				}
				.need_input {
					resumes++
					if resumes > 1024 {
						return error('job ${meta.name}: pass ${pass.name} exceeded 1024 host-feedback resumes')
					}
					request := HostRequestV2{
						kind:         step.request.kind
						payload:      step.request.payload
						priority:     pass.priority
						prefetch:     pass.prefetch
						needed_after: pass.name
					}
					apply_v2_input(backend, meta, res, request, resolver, ring_offsets)!
				}
			}
		}
		b.set_fence(pass.name)!
		fut.fences[i].done <- true
	}
	return read_v2_results(backend, meta, res)!
}

fn apply_v2_input(backend JobBackendV2, meta JobMetadataV2, res V2Resources,
	request HostRequestV2, resolver ?Resolver, ring_offsets map[string]int) ! {
	mut b := backend
	input := resolve_v2_request(resolver, request)!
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

fn resolve_v2_request(resolver ?Resolver, request HostRequestV2) !JobInputV2 {
	r := resolver or { return error('job: host feedback request ${request.kind} requires a resolver') }
	if r is BatchResolver {
		return r.resolve_batch([request])!
	}
	if r is ResolverV2 {
		return r.resolve_with_hint(request)!
	}
	input := r.resolve(request.kind, request.payload)!
	return JobInputV2{
		buffers: input.buffers
	}
}
