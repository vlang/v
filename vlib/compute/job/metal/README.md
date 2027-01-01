# Metal job backend

The `metal` package implements `job.JobBackend` for Apple Silicon macOS using
Metal compute shaders. It executes a job's passes by compiling the job's
`source` string as a Metal shader and dispatching it with the bound buffers.

## State-buffer convention

Each pass launch allocates a 1024-element `[]u32` state buffer that the
Metal kernel fills in place. The first three words are interpreted as:

- `state[0]` — status: `0` done, `1` need_input, `2` failed.
- `state[1]` — payload byte length.
- `state[2..]` — payload bytes encoded as UTF-8, one byte per word.

A status of `1` becomes a `job.JobStep` of kind `.need_input` whose
`request.kind` is the payload string (with an empty payload slice). A status
of `2` becomes a `.failed` step whose `message` is the payload string. Any
other status is reported as an error.

## `source` field

`job.JobMetadata.source` carries the Metal shader source compiled and
dispatched by this backend. Other backends ignore it.

## `$if` gating

`metal_impl.v` is wrapped in `$if macos && arm64` and `metal_stub.v` in
`$if !macos || !arm64`, so the module type-checks on every platform. On
unsupported platforms the stub constructor succeeds (so support can be
probed) while every mutating operation returns an error mentioning
`requires Metal`.

## Status

This backend has not yet been validated on hardware.
