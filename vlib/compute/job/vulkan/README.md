# compute.job.vulkan

Vulkan implementation of the `compute.job.JobBackend` interface.

## Overview

This backend reuses the existing hand-written Vulkan compute binding in
`compute.vulkan`. It wraps `compute.vulkan.new_device()` and dispatches a
single compute pass through the existing `compute.Backend` primitives
(`create_buffer`, `write_buffer`, `register_program` with metadata,
`register_pipeline`, `CommandBuffer` begin/set_pipeline/bind_buffer/dispatch/
end, `submit`, `wait_event`).

## Requirements

Build with `-d vulkan` to enable the Vulkan backend. Without that define the
module compiles to a stub whose operations report that the define is
required.

## Behaviour

- Single-pass dispatch only; there is no host-feedback channel in v1, so
  `launch_pass` always reports `.done` on success.
- State-buffer convention: no state buffer is written by the shader in this
  minimal path; host feedback is not available.
- Not validated on hardware.

## Limitations

- Requires a SPIR-V artifact reachable from the synthetic metadata; without
  one, `launch_pass` reports `.failed`.
- Multi-pass jobs run as independent dispatches sharing declared buffers.