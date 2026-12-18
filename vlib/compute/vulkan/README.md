# compute.vulkan

A Vulkan compute backend for `vlib/compute`. It implements the `compute.Backend`
contract on a real Vulkan device and can dispatch SPIR-V compute shaders.

The backend is compiled only with `-d vulkan`, so ordinary V builds never need
the Vulkan SDK:

```sh
v -d vulkan run example.v
```

## Build requirements

- The Vulkan headers and loader (the Vulkan SDK, or a driver-provided
  `vulkan-1`).
- C flags that point at the headers and linker flags for the loader. V passes
  the `CFLAGS` and `LDFLAGS` environment variables to the C toolchain, so the
  module does not hardcode SDK paths. For example, on Windows with the Vulkan
  SDK in `scoop`:

```powershell
$env:CFLAGS  = '-IC:\Users\MR\scoop\apps\vulkan\current\Include'
$env:LDFLAGS = 'C:\Windows\System32\vulkan-1.dll'
```

## Use

```v
import compute
import compute.vulkan

mut device := vulkan.new_device()!
// ... use device like any other compute.Device ...
device.close()!
```

`new_device` returns a `compute.Device` whose backend reports the `execute` and
`host_memory` capabilities. Without `-d vulkan` it returns an error that names
the flag.

## Limits

- Compute only; graphics stages are not implemented.
- Buffers use device-local memory when the device has it, with mapped
  host-visible staging buffers for upload and download. Transfers are explicit
  and synchronous; asynchronous staging rings are future work.
- Pipelines are built from the program's `spirv` target. A program without one
  cannot create a pipeline.
- One queue and one command buffer per submission; descriptor sets follow the
  reflected set indices. Dispatch is asynchronous and completes when its event
  is waited on.
- Resources must not be released while an event that uses them is pending; the
  backend reports that as an error.

## Testing

The tests in `vulkan_test.v` run in both modes: without `-d vulkan` they check
the stub error, and with it they create a real device, dispatch
`testdata/write_value.slang` (compiled with `slangc`) and read the written value
back. The dispatch test is skipped when `slangc` is not installed.
