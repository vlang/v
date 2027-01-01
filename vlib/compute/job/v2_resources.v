module job

// job_metadata_v2_schema_version is the schema version for jobs that use
// first-class textures, samplers, uniforms, fences, streaming and pass DAGs.
// Schema v1 (job_metadata_schema_version) remains unchanged and supported.
pub const job_metadata_v2_schema_version = 2

// TextureFormat names the texel layout of a job texture.
pub enum TextureFormat {
	rgba8_unorm
	rgba32_float
	r32_uint
}

// SamplerFilter selects the filtering mode used when reading a texture.
pub enum SamplerFilter {
	nearest
	linear
}

// SamplerAddress selects how out-of-range texture coordinates are handled.
pub enum SamplerAddress {
	clamp_to_edge
	repeat
	mirror_repeat
}

// ResourceKind identifies the kind of a resource binding in a pass.
pub enum ResourceKind {
	texture
	sampler
	uniform
}

// TextureSpec describes one texture the host allocates and stages for a job.
pub struct TextureSpec {
pub mut:
	name   string
	format TextureFormat
	width  int
	height int
	// usage is one of 'sampled', 'storage', or 'render_target'.
	usage string
}

// SamplerSpec describes how a pass samples a texture.
pub struct SamplerSpec {
pub mut:
	name       string
	filter     SamplerFilter
	address    SamplerAddress
	normalized bool
}

// UniformSpec describes one small constant/uniform block of `size` bytes.
pub struct UniformSpec {
pub mut:
	name string
	size int
}

// ResourceBinding describes how a pass binds a declared texture, sampler,
// or uniform. `kind` selects which resource table `name` refers to.
pub struct ResourceBinding {
pub mut:
	name  string
	kind  ResourceKind
	index int
}

// StreamSpec declares ring-buffer or partial-update behavior for a buffer.
// `ring_slots` of 1 means a single frame allocation; values above 1 turn the
// buffer into a ring that advances one slot per submitted frame.
pub struct StreamSpec {
pub mut:
	buffer          string
	ring_slots      int
	stride          int
	partial_updates bool
	dynamic         bool
}

// PassDescV2 extends a v1 pass with resource bindings, explicit pass
// dependencies, and priority/prefetch hints for host feedback.
pub struct PassDescV2 {
pub mut:
	name                  string
	entry                 string
	bindings              []BindingDesc
	resources             []ResourceBinding
	threads               []u32
	required_capabilities []string
	depends_on            []string
	priority              int
	prefetch              []string
}

// JobMetadataV2 is the frontend-neutral description of a general-purpose job.
// It is a separate schema from JobMetadata (v1) so existing metadata documents
// and backends are not changed.
pub struct JobMetadataV2 {
pub mut:
	schema_version        int
	name                  string
	source                string
	profile               string
	target                string
	buffers               []BufferSpec
	textures              []TextureSpec
	samplers              []SamplerSpec
	uniforms              []UniformSpec
	passes                []PassDescV2
	required_capabilities []string
	streams               []StreamSpec
}

// from_v1 lifts a v1 JobMetadata into v2 without changing its semantics.
pub fn JobMetadataV2.from_v1(meta JobMetadata) JobMetadataV2 {
	mut passes := []PassDescV2{cap: meta.passes.len}
	for pass in meta.passes {
		passes << PassDescV2{
			name:                  pass.name
			entry:                 pass.entry
			bindings:              pass.bindings
			threads:               pass.threads
			required_capabilities: pass.required_capabilities
		}
	}
	return JobMetadataV2{
		schema_version:        job_metadata_v2_schema_version
		name:                  meta.name
		source:                meta.source
		profile:               meta.profile
		target:                meta.target
		buffers:               meta.buffers
		passes:                passes
		required_capabilities: meta.required_capabilities
	}
}

// to_v1 narrows a v2 metadata value when only v1 features are used.
pub fn (m JobMetadataV2) to_v1() !JobMetadata {
	if m.textures.len > 0 || m.samplers.len > 0 || m.uniforms.len > 0 || m.streams.len > 0 {
		return error('job metadata ${m.name}: v2 resources or streams cannot be represented in v1')
	}
	for pass in m.passes {
		if pass.resources.len > 0 || pass.depends_on.len > 0 {
			return error('job metadata ${m.name}: pass ${pass.name} uses v2 bindings or dependencies')
		}
	}
	mut passes := []PassDesc{cap: m.passes.len}
	for pass in m.passes {
		passes << PassDesc{
			name:                  pass.name
			entry:                 pass.entry
			bindings:              pass.bindings
			threads:               pass.threads
			required_capabilities: pass.required_capabilities
		}
	}
	return JobMetadata{
		schema_version:        job_metadata_schema_version
		name:                  m.name
		source:                m.source
		profile:               m.profile
		target:                m.target
		buffers:               m.buffers
		passes:                passes
		required_capabilities: m.required_capabilities
	}
}

// JobBackendV2 extends JobBackend with first-class texture, sampler and
// uniform staging plus explicit pass fences. Backends that do not implement it
// keep working with the v1 JobDevice.
pub interface JobBackendV2 {
	JobBackend
mut:
	begin_job_v2(meta JobMetadataV2) !int
	create_texture(spec TextureSpec) !int
	destroy_texture(id int) !
	write_texture(id int, offset int, data []u8) !
	read_texture(id int) ![]u8
	create_sampler(spec SamplerSpec) !int
	destroy_sampler(id int) !
	set_uniform(name string, data []u8) !
	set_fence(name string) !
	wait_fence(name string) !
	set_ring_offset(name string, offset int) !
	pre_pass(pass_index int) !
}

// StagedResourceStore holds host-staged textures and samplers for backends
// whose native kernel bridge does not bind texture objects yet. It lets those
// backends implement JobBackendV2 resource staging with range-checked uploads
// and downloads without changing the v1 kernel ABI.
pub struct StagedResourceStore {
pub mut:
	textures      map[int]TextureSpec
	texture_names map[string]int
	texture_data  map[int][]u8
	samplers      map[int]SamplerSpec
	sampler_names map[string]int
	next_texture  int
	next_sampler  int
}

// new_staged_resource_store returns an empty host-staged resource store.
pub fn new_staged_resource_store() StagedResourceStore {
	return StagedResourceStore{
		textures:      map[int]TextureSpec{}
		texture_names: map[string]int{}
		texture_data:  map[int][]u8{}
		samplers:      map[int]SamplerSpec{}
		sampler_names: map[string]int{}
		next_texture:  1
		next_sampler:  1
	}
}

// create_texture allocates zeroed packed texels for `spec`.
pub fn (mut s StagedResourceStore) create_texture(spec TextureSpec) !int {
	size := spec.byte_size()!
	id := s.next_texture
	s.next_texture++
	s.textures[id] = spec
	s.texture_names[spec.name] = id
	s.texture_data[id] = []u8{len: size}
	return id
}

// destroy_texture releases the texture with `id`.
pub fn (mut s StagedResourceStore) destroy_texture(id int) ! {
	if id !in s.textures {
		return error('job: unknown texture id ${id}')
	}
	s.texture_names.delete(s.textures[id].name)
	s.textures.delete(id)
	s.texture_data.delete(id)
}

// write_texture copies `data` into the texture at `offset`.
pub fn (mut s StagedResourceStore) write_texture(id int, offset int, data []u8) ! {
	mut bytes := s.texture_data[id] or { return error('job: unknown texture id ${id}') }
	if offset < 0 || data.len < 0 || offset + data.len > bytes.len {
		return error('job: texture write of ${data.len} bytes at offset ${offset} ' +
			'exceeds size ${bytes.len}')
	}
	copy(mut bytes[offset..offset + data.len], data)
	s.texture_data[id] = bytes
}

// read_texture returns a copy of the texture's packed bytes.
pub fn (s &StagedResourceStore) read_texture(id int) ![]u8 {
	bytes := s.texture_data[id] or { return error('job: unknown texture id ${id}') }
	return bytes.clone()
}

// create_sampler registers a sampler description and returns its id.
pub fn (mut s StagedResourceStore) create_sampler(spec SamplerSpec) !int {
	id := s.next_sampler
	s.next_sampler++
	s.samplers[id] = spec
	s.sampler_names[spec.name] = id
	return id
}

// destroy_sampler releases the sampler with `id`.
pub fn (mut s StagedResourceStore) destroy_sampler(id int) ! {
	if id !in s.samplers {
		return error('job: unknown sampler id ${id}')
	}
	s.sampler_names.delete(s.samplers[id].name)
	s.samplers.delete(id)
}

// close drops every staged texture and sampler.
pub fn (mut s StagedResourceStore) close() {
	s.textures.clear()
	s.texture_names.clear()
	s.texture_data.clear()
	s.samplers.clear()
	s.sampler_names.clear()
}

// byte_size returns the number of bytes one texel of `format` occupies.
pub fn (f TextureFormat) byte_size() int {
	return match f {
		.rgba8_unorm { 4 }
		.rgba32_float { 16 }
		.r32_uint { 4 }
	}
}

// byte_size returns the packed size of a texture with `spec`.
pub fn (s TextureSpec) byte_size() !int {
	if s.width <= 0 || s.height <= 0 {
		return error('job: texture ${s.name} has invalid dimensions ${s.width}x${s.height}')
	}
	if s.usage !in ['sampled', 'storage', 'render_target'] {
		return error('job: texture ${s.name} has unsupported usage ${s.usage}')
	}
	return s.width * s.height * s.format.byte_size()
}

// texture_bytes_per_row returns the row stride in bytes for `spec`.
pub fn (s TextureSpec) bytes_per_row() int {
	return s.width * s.format.byte_size()
}
