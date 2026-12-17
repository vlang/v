## Description

`sokol.memory` provides the allocation and logging callbacks used by the
sokol bindings. `FnAllocatorAlloc`, `FnAllocatorFree` and `FnLogCb` are the
function types stored in the C allocator and logger structs, and `salloc`,
`sfree` and `slog` are default implementations backed by V's allocator and
stderr.

Compile with `-d trace_sokol_memory` to log every allocation and free, and
with `-d trace_sokol_memory_salloc_backtrace` or
`-d trace_sokol_memory_sfree_backtrace` to also print a backtrace.

```v
import sokol.memory

fn main() {
	ptr := memory.salloc(64, unsafe { nil })
	memory.sfree(ptr, unsafe { nil })
}
```
