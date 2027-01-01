# compute

`compute` is the V-side contract for heterogeneous compute described by
[RFC 39](https://github.com/vlang/rfcs/pull/39). It does not talk to a GPU yet:
it defines the versioned metadata and manifest formats that a shader build
tool and a future device runtime share.

## Program metadata

A compiled program is described by a `ProgramMetadata` JSON document, usually
written as `program.vmeta` next to its artifacts:

```json
{
    "schema_version": 1,
    "source": {
        "language": "slang",
        "compiler": "slangc",
        "compiler_version": "2026.17",
        "source_hash": "..."
    },
    "targets": [
        {
            "format": "spirv",
            "profile": "",
            "artifact_path": "spirv/main.spv",
            "artifact_hash": "..."
        }
    ],
    "entry_points": [
        {
            "name": "main",
            "stage": "compute",
            "workgroup_size": [64, 1, 1],
            "resources": [
                {
                    "name": "values",
                    "kind": "structuredBuffer",
                    "access": "readWrite",
                    "group_or_set": 0,
                    "binding": 0,
                    "element_type": "float32",
                    "array_shape": "",
                    "minimum_size": 0,
                    "layout": ""
                }
            ],
            "required_capabilities": []
        }
    ]
}
```

`artifact_path` is always relative to the directory holding the metadata, so a
program directory can be moved as a unit. `artifact_hash` is a lowercase hex
SHA-256 of the artifact; an empty hash means that no hash was provided.

Use `read_metadata` / `decode_metadata` to load and validate a document,
`load_program` to also verify every artifact, and `encode` / `encode_pretty`
to write one back.

## Manifest

The optional `.vcompute` manifest is a TOML build description, not a shader
language:

```toml
version = 1

[[program]]
name = "vector_add"
source = "kernels/vector_add.slang"
entries = ["main"]
targets = ["spirv"]
```

`read_manifest` / `decode_manifest` parse and validate it. Source extensions
are limited to `.slang` and `.wgsl`.

## Host API

`runtime.v` defines the V-facing runtime concepts: a `Device` wrapping a
`Backend`, byte-addressed `Buffer`s with explicit `upload`/`download`,
2D `Texture`s and `Sampler`s, `Program`s registered from metadata,
`Pipeline`s per entry point, `CommandBuffer` recording and `Event`
completion.

The command buffer validates what it can: a binding must exist in the entry
point's reflected resources and a buffer must be large enough for the
resource's `minimum_size`. It records commands; only `Device.submit` hands
them to the backend.

`software.v` provides `new_software_backend()`, a host-memory backend for
tests and tooling. It reports `host_memory` but not `execute`, so it rejects
dispatches instead of pretending to run shaders.

`compute.vulkan` (in `vulkan/`) is a real Vulkan compute backend. It is
compiled only with `-d vulkan` and needs the Vulkan headers and loader; see its
README for the required `CFLAGS`/`LDFLAGS`.

## Multi-pass jobs (`compute.job`)

`compute.job` (in `job/`) is a general, multi-pass job abstraction on top of
the host API. A `JobMetadata` document declares the buffers a job needs, the
passes that run in order, and the capabilities the host must provide. It does
not describe a shader format or a specific device: the same metadata can be
run against any backend that implements the job protocol.

`JobBackend` is the implementation contract behind a `JobDevice`: it allocates
and stages buffers, begins and ends jobs, and launches one pass at a time.
`launch_pass` returns a `JobStep`: `.done`, `.failed` with a message, or
`.need_input` with a `HostRequest` when the pass needs host-supplied buffer
data before it can continue. `JobDevice` wraps a backend, validates metadata,
allocates and stages buffers, launches passes in order, drives host feedback
through a caller-supplied `Resolver`, and reads every buffer back into a
`JobResult`.

Backends are provided behind feature flags and cross-platform stubs:

- `new_software_job_backend()` — host-memory backend for tests and tooling
  (always available; never executes).
- `compute.job.metal` — Metal, gated `macos && arm64` (no flag required).
- `compute.job.cuda` — CUDA, gated `-d cuda`.
- `compute.job.vulkan` — Vulkan, gated `-d vulkan` (reuses `compute.vulkan`;
  single pass, no host feedback in v1).

`JobMetadata` carries three additive, backend-facing fields beyond the core
schema: `source` (backend program source, e.g. a Metal shader), `profile`
(target profile/architecture hint, e.g. `sm_80`), and `target` (target format
hint, e.g. `spirv`). All are optional and default to empty.

`new_software_job_backend()` reports `multi_pass` and `host_feedback` but never
executes passes or modifies buffer contents.

### General-purpose v2 layer

`JobMetadataV2`, `JobBackendV2`, and `JobDeviceV2` extend the job contract for
all computational workloads, including latency-sensitive text rendering:
first-class textures/samplers/uniforms, async `run_async` with pass fences,
ring-buffer streaming with partial updates, priority/prefetch host feedback,
SDF/atlas templates with a host-memory text executor, and explicit pass DAGs.
See `job/README.md` for the phase-by-phase description. Schema v1 and the v1
API remain unchanged.

## Limits

This is an early contract, not a complete GPU programming model. The default
build has no executing backend: the software backend only moves bytes, and the
Vulkan backend is opt-in. Reflection is supplied by the shader toolchain rather
than inferred from the shader source. A program currently records at most one
artifact per target format, WGSL bindings come from the explicit declarations in
the source, and Slang reflection is recorded per entry point rather than per
target.

