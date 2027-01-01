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

## General-purpose v2 (roadmap phases A–F)

The v2 layer is additive on top of the v1 contract: `JobMetadata`,
`JobBackend`, `JobDevice`, and schema v1 are unchanged. New code uses
`JobMetadataV2` (schema version 2), `JobBackendV2`, and `JobDeviceV2`:

- **A — resources:** `TextureSpec`, `SamplerSpec`, `UniformSpec`, and
  `ResourceBinding` are first-class in metadata and in `JobBackendV2`.
  `SoftwareJobBackendV2` stages RGBA8/RGBA32F/R32UINT textures, samplers,
  uniforms, and pass fences in host memory. The Vulkan backend stages
  textures and samplers as Vulkan images via `compute.Device` and binds
  them through `CommandBuffer.bind_texture`/`bind_sampler`; Metal and
  CUDA use `StagedResourceStore` and pass staged texture bytes and
  sampler descriptors as additional kernel arguments after the state
  buffer (v1 kernels ignore extra arguments). Native GPU binding paths
  are type-checked across targets but are not validated on hardware here.
- **B — async & fences:** `JobDeviceV2.run_async` returns a `JobFuture`
  immediately without blocking the host thread. Callers wait on the whole
  job (`future.wait()`), a pass index (`wait_pass`), or a named fence
  (`wait_fence`). Backends see explicit `set_fence`/`wait_fence` calls and
  an optional `pre_pass` hook that runs outside the device lock. All three
  hardware bridges wait for device completion before `launch_pass`
  returns, so backend fences signal real device completion.
- **C — streaming:** `StreamSpec` declares ring-buffer slots, stride,
  and partial updates. `begin_session`/`submit_frame`/`end_session` reuse
  backend allocations across frames; `BufferSlice` writes only changed
  ranges, routed through the current ring slot.
- **D — host feedback:** `HostRequestV2` carries priority, prefetch hints,
  and the pass that needs the data. Every dependency wave collects all
  paused passes' requests into one priority-ordered batch for
  `BatchResolver.resolve_batch`; `ResolverV2` receives hints per request,
  and `JobInputV2` can supply speculative `PrefetchEntry` writes.
- **E — text-rendering templates:** `sdf_generation_metadata`,
  `sdf_rasterization_metadata`, `GlyphAtlas` (shelf packing, blit,
  texture/sampler descriptors), and `TextSoftwareBackend` implement the
  shape -> atlas lookup -> SDF rasterize -> composite pipeline on host
  memory.
- **F — topology & ergonomics:** `PassDescV2.depends_on` describes an
  explicit DAG; `topological_pass_order` validates it (including cycles),
  and `ready_after` computes the scheduling frontier. All ready passes in
  a wave are launched concurrently and synchronized with backend fences
  before dependents start. `text_pipeline_metadata` composes the four text
  passes with shared atlas resources and optional streaming.

### CPU / GPU split for text rendering

Shaping and layout stay on the CPU: they produce UTF-8 text, glyph keys,
and packed atlas rectangles via `GlyphAtlas`. The GPU half consumes the
atlas texture, sampler, uniform blocks, and shaped glyph IDs: SDF
generation produces the atlas SDF, rasterization samples it for each
pixel, and composition blends coverage into the color target. The
software backend executes the same pass entries on host memory so the
pipeline can be validated end-to-end without a GPU.

## Additive

This module is additive. It adds a new `compute.job` submodule and
leaves the existing `compute` API unchanged. The software job backends
are test and tooling aids; GPU backends come from the separate
`compute.job.metal`, `compute.job.cuda`, and `compute.job.vulkan`
submodules, and hardware paths are not validated here.
