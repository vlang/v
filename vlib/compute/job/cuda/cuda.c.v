module cuda

$if cuda ? {
	#flag -lcuda
	#include <cuda.h>

	fn C.cuInit(flags u32) int
	fn C.cuDeviceGet(dev &i32, ordinal int) int
	fn C.cuCtxCreate(ctx &voidptr, flags u32, dev i32) int
	fn C.cuModuleLoadData(mod &voidptr, image voidptr) int
	fn C.cuModuleGetFunction(func &voidptr, mod voidptr, name &char) int
	fn C.cuMemAlloc(dptr &u64, bytes uint) int
	fn C.cuMemcpyHtoD(dst u64, src voidptr, bytes uint) int
	fn C.cuMemsetD32(dst u64, val u32, count uint) int
	fn C.cuLaunchKernel(f voidptr, grid_dim_x u32, grid_dim_y u32, grid_dim_z u32,
		block_dim_x u32, block_dim_y u32, block_dim_z u32, shared_mem_bytes u32,
		h_stream voidptr, kernel_params &&voidptr, extra voidptr) int
	fn C.cuCtxSynchronize() int
	fn C.cuMemcpyDtoH(dst voidptr, src u64, bytes uint) int
	fn C.cuMemFree(dptr u64) int
	fn C.cuModuleUnload(mod voidptr) int
	fn C.cuCtxDestroy(ctx voidptr) int

	// cuda_launch compiles `source` as PTX, binds `buffers` at indices 0..n-1
	// and a zero-initialized 1024-u32 state buffer at index n, dispatches
	// `entry` with grid/block dimensions derived from `threads`, and copies
	// the state buffer back into `state`.
	fn cuda_launch(source string, entry string, buffers [][]u8, threads []u32,
		mut state []u32) ! {
		if buffers.len == 0 {
			return error('cuda: no buffers')
		}
		if state.len != 1024 {
			return error('cuda: state must have 1024 entries, got ${state.len}')
		}
		for i, buffer in buffers {
			if buffer.len == 0 {
				return error('cuda: buffer ${i} has zero size')
			}
		}
		if threads.len == 0 || threads.len > 3 {
			return error('cuda: threads must have between 1 and 3 entries, got ${threads.len}')
		}
		for count in threads {
			if count == 0 {
				return error('cuda: threads must be at least 1')
			}
		}
		mut dispatch_threads := threads.clone()
		for dispatch_threads.len < 3 {
			dispatch_threads << 1
		}
		// Initialize the driver and create a context.
		if C.cuInit(0) != 0 {
			return error('cuda: cuInit failed')
		}
		mut dev := i32(0)
		if C.cuDeviceGet(&dev, 0) != 0 {
			return error('cuda: no CUDA device')
		}
		mut ctx := voidptr(0)
		if C.cuCtxCreate(&ctx, 0, dev) != 0 {
			return error('cuda: cuCtxCreate failed')
		}
		// Load the module from PTX source.
		mut mod := voidptr(0)
		if C.cuModuleLoadData(&mod, voidptr(source.str)) != 0 {
			C.cuCtxDestroy(ctx)
			return error('cuda: cuModuleLoadData failed')
		}
		mut func := voidptr(0)
		if C.cuModuleGetFunction(&func, mod, &char(entry.str)) != 0 {
			C.cuModuleUnload(mod)
			C.cuCtxDestroy(ctx)
			return error('cuda: function ${entry} unavailable')
		}
		// Allocate and populate device buffers.
		mut d_buffers := []u64{len: buffers.len}
		for i, buffer in buffers {
			mut dptr := u64(0)
			if C.cuMemAlloc(&dptr, uint(buffer.len)) != 0 {
				C.cuCtxDestroy(ctx)
				return error('cuda: cuMemAlloc failed for buffer ${i}')
			}
			d_buffers[i] = dptr
			if C.cuMemcpyHtoD(dptr, buffer.data, uint(buffer.len)) != 0 {
				C.cuMemFree(dptr)
				C.cuCtxDestroy(ctx)
				return error('cuda: cuMemcpyHtoD failed for buffer ${i}')
			}
		}
		// State buffer.
		mut d_state := u64(0)
		if C.cuMemAlloc(&d_state, uint(1024 * 4)) != 0 {
			for dptr in d_buffers {
				C.cuMemFree(dptr)
			}
			C.cuCtxDestroy(ctx)
			return error('cuda: cuMemAlloc failed for state buffer')
		}
		C.cuMemsetD32(d_state, 0, 1024)
		// Build kernel parameter array: pointers to each device pointer.
		// Taking the address of the device pointer slots requires unsafe.
		mut args := []voidptr{len: buffers.len + 1, init: voidptr(0)}
		for i in 0 .. buffers.len {
			unsafe {
				args[i] = voidptr(&d_buffers[i])
			}
		}
		unsafe {
			args[buffers.len] = voidptr(&d_state)
		}
		// Grid/block dimensions.
		mut t0 := int(threads[0])
		if t0 < 256 {
			t0 = 256
		}
		grid := u32((t0 + 255) / 256)
		if C.cuLaunchKernel(func, grid, 1, 1, 256, 1, 1, 0, voidptr(0),
			&args[0], voidptr(0)) != 0 {
			C.cuMemFree(d_state)
			for dptr in d_buffers {
				C.cuMemFree(dptr)
			}
			C.cuModuleUnload(mod)
			C.cuCtxDestroy(ctx)
			return error('cuda: cuLaunchKernel failed')
		}
		if C.cuCtxSynchronize() != 0 {
			C.cuMemFree(d_state)
			for dptr in d_buffers {
				C.cuMemFree(dptr)
			}
			C.cuModuleUnload(mod)
			C.cuCtxDestroy(ctx)
			return error('cuda: cuCtxSynchronize failed')
		}
		// Copy state back.
		unsafe {
			C.cuMemcpyDtoH(voidptr(&state[0]), d_state, uint(1024 * 4))
		}
		// Cleanup.
		C.cuMemFree(d_state)
		for dptr in d_buffers {
			C.cuMemFree(dptr)
		}
		C.cuModuleUnload(mod)
		C.cuCtxDestroy(ctx)
	}
}
