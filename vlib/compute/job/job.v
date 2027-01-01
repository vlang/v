module job

import compute

// job_metadata_schema_version is the job metadata schema version this module
// reads and writes.
pub const job_metadata_schema_version = 1

// JobCapability names an optional device feature a job backend can report.
pub enum JobCapability {
	multi_pass
	host_feedback
}

// BufferSpec describes one buffer a job declares and the host allocates.
pub struct BufferSpec {
pub mut:
	name  string
	size  u64
	usage compute.BufferUsage
}

// BindingDesc describes how a pass binds one declared buffer.
pub struct BindingDesc {
pub mut:
	buffer string
	offset u64
	size   u64
	// access is one of 'read', 'write', or 'readWrite'.
	access string
}

// PassDesc describes one pass of a job: its entry point, buffer bindings,
// dispatch dimensions, and required capabilities.
pub struct PassDesc {
pub mut:
	name                  string
	entry                 string
	bindings              []BindingDesc
	threads               []u32
	required_capabilities []string
}

// JobMetadata is the frontend-neutral description of a job: the buffers it
// needs, the passes that run in order, and what the host must provide.
pub struct JobMetadata {
pub mut:
	schema_version int
	name           string
	// source is the backend-specific program source for the job (for example,
	// a Metal shader). It is consumed by backends that execute source directly.
	source string
	// Target profile or architecture hint (for example 'sm_80' or 'spirv1.6');
	// empty means backend default.
	profile string
	// Target format hint (for example 'spirv' or 'wgsl'); empty means backend
	// default.
	target                string
	buffers               []BufferSpec
	passes                []PassDesc
	required_capabilities []string
}

// PassBinding is a resolved binding for one launch: the backend buffer id
// and the position of the binding in the pass description.
pub struct PassBinding {
pub mut:
	buffer_id int
	index     int
}

// JobStepKind identifies the outcome of one pass launch.
pub enum JobStepKind {
	done
	need_input
	failed
}

// HostRequest describes host input a backend needs before it can continue
// a pass that returned `.need_input`.
pub struct HostRequest {
pub mut:
	kind    string
	payload []u8
}

// JobStep is the result of one pass launch.
pub struct JobStep {
pub mut:
	kind    JobStepKind
	request HostRequest
	message string
}

// JobInput is host-supplied buffer data provided in response to a
// `.need_input` step.
pub struct JobInput {
pub mut:
	buffers map[string][]u8
}

// JobResult is the buffer data read back after all passes complete.
pub struct JobResult {
pub mut:
	buffers map[string][]u8
}

// Resolver supplies host input for a `.need_input` step. It is called with
// the request's kind and payload and must return buffer data keyed by the
// buffer names declared in the job metadata.
pub interface Resolver {
	resolve(kind string, payload []u8) !JobInput
}
