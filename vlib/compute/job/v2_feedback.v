module job

// NullResolver is a resolver for jobs that never request host feedback.
pub struct NullResolver {}

// resolve rejects unexpected host feedback requests.
pub fn (r NullResolver) resolve(kind string, payload []u8) !JobInput {
	return error('job: unexpected host feedback request ${kind}')
}

// HostRequestV2 extends a v1 host request with priority, prefetch hints, and
// the pass that will need the data next.
pub struct HostRequestV2 {
pub mut:
	kind         string
	payload      []u8
	priority     int
	prefetch     []string
	needed_after string
}

// PrefetchEntry staging data for a resource the resolver knows will be needed
// by an upcoming pass.
pub struct PrefetchEntry {
pub mut:
	name   string
	offset int
	data   []u8
}

// JobInputV2 is a host response to one or more v2 feedback requests. It may
// supply buffers, textures, uniform blocks, and speculative prefetch writes.
pub struct JobInputV2 {
pub mut:
	buffers  map[string][]u8
	textures map[string][]u8
	uniforms map[string][]u8
	prefetch []PrefetchEntry
}

// BatchResolver receives all pending feedback requests of a scheduling wave
// in one call, so a single host callback can supply multiple resources.
pub interface BatchResolver {
	resolve_batch(requests []HostRequestV2) !JobInputV2
}

// ResolverV2 receives priority and prefetch hints alongside each request.
pub interface ResolverV2 {
	resolve_with_hint(request HostRequestV2) !JobInputV2
}

// sort_requests_by_priority returns requests ordered from highest priority
// to lowest, preserving the relative order of equal-priority requests.
pub fn sort_requests_by_priority(requests []HostRequestV2) []HostRequestV2 {
	mut result := []HostRequestV2{cap: requests.len}
	for priority in [3, 2, 1, 0, -1] {
		for request in requests {
			if request.priority == priority {
				result << request
			}
		}
	}
	return result
}

// collect_v2_requests gathers the first feedback request of every ready pass
// in a wave, ordered by priority and then by pass order.
pub fn collect_v2_requests(meta JobMetadataV2, order []int, steps []JobStep) []HostRequestV2 {
	mut requests := []HostRequestV2{}
	for pos, index in order {
		if pos >= steps.len || steps[pos].kind != .need_input {
			continue
		}
		pass := meta.passes[index]
		requests << HostRequestV2{
			kind:         steps[pos].request.kind
			payload:      steps[pos].request.payload
			priority:     pass.priority
			prefetch:     pass.prefetch
			needed_after: pass.name
		}
	}
	return sort_requests_by_priority(requests)
}
