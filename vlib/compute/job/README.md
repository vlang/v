# compute.job

`compute.job` is a general, multi-pass job abstraction on top of the
`compute` host API. A `JobMetadata` document declares the buffers a job
needs, the passes that run in order, and the capabilities the host must
provide. It does not describe a shader format or a specific device: the
same metadata can be run against any backend that implements the job
protocol.

## JobBackend and JobDevice

`JobBackend` is the implementation contract behind a `JobDevice`. A
backend allocates and stages buffers, begins and ends jobs, and launches
one pass at a time. `launch_pass` returns a `JobStep`: `.done` when the
pass completed, `.failed` with a message when it failed, or `.need_input`
with a `HostRequest` when the pass needs host-supplied buffer data
before it can continue.

`JobDevice` is the host-side entry point. It wraps a `JobBackend`,
validates job metadata, allocates the declared buffers, uploads the
caller's inputs, and launches the passes in order. When a pass returns
`.need_input`, the device calls the caller-supplied `Resolver` with the
request's kind and payload, writes the returned `JobInput` buffers into
the existing buffers, and launches the same pass again. After all passes
complete it reads every buffer back into a `JobResult` and ends the job.

## Software backend

`new_software_job_backend()` returns a host-memory backend for tests and
tooling. It reports `multi_pass` and `host_feedback` and moves bytes
between buffers, but it never executes passes and never modifies buffer
contents. Its simulation rule is deliberately simple: a pass whose
`required_capabilities` contains `host_feedback` returns `.need_input`
with a request of kind `feedback` and the pass name as the payload on
its first launch only; a later launch of the same pass in the same job
returns `.done`. All other passes return `.done` immediately.

## Backends

Backends implement `JobBackend` and are provided behind feature flags with
cross-platform stubs so the module type-checks everywhere:

- `new_software_job_backend()` — host-memory backend for tests and tooling.
  Always available; reports `multi_pass` and `host_feedback` but never
  executes passes or modifies buffer contents.
- `compute.job.metal` — Metal backend, gated `macos && arm64` (no flag
  required). Real path uses the Metal single-pass dispatch bridge.
- `compute.job.cuda` — CUDA backend, gated `-d cuda`.
- `compute.job.vulkan` — Vulkan backend, gated `-d vulkan`, reusing
  `compute.vulkan` (single pass, no host feedback in v1).

## Metadata fields

`JobMetadata` carries three additive, backend-facing fields beyond the core
schema (all optional, default empty):

- `source` — backend program source (e.g. a Metal shader or PTX).
- `profile` — target profile/architecture hint (e.g. `sm_80`, `spirv1.6`).
- `target` — target format hint (e.g. `spirv`, `wgsl`).

## Additive

This module is additive. It adds a new `compute.job` submodule and
leaves the existing `compute` API unchanged. The software job backend
is a test and tooling aid only; this module does not claim GPU support,
and no executing backend is provided here.
