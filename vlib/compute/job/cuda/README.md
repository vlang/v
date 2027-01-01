# compute.job.cuda

CUDA backend for `compute.job`.

The CUDA backend implements `job.JobBackend` on top of the CUDA driver
API. Buffers are host-staging byte slices; jobs are kept in a map keyed
by an integer id. A pass is executed by loading `JobMetadata.source` as
PTX, binding buffers `0..n-1` and a 1024-u32 state buffer at index `n`,
and launching the entry point with grid/block dimensions derived from the
pass threads.

State-buffer convention (identical to the Metal backend):

- `state[0]`: status (`0` done, `1` need input, `2` failed)
- `state[1]`: payload length
- `state[2..]`: payload bytes

The `JobMetadata.profile` field carries a target profile or architecture
hint (for example `sm_80`); an empty value means the backend default.

Build with `-d cuda` to enable the backend. Without the flag the module
compiles a stub whose constructor succeeds but whose mutating operations
return `compute.job.cuda: build with -d cuda to enable`.

This backend is not validated on hardware.
