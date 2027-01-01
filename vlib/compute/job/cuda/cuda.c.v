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
	// the state buffer back into `state`. Staged textures are appended as
	// device buffers after the state buffer, followed by an optional sampler
	// descriptor array (filter/address u32 pairs); v1 kernels ignore them.
	fn cuda_launch(source string, entry string, buffers [][]u8, threads []u32,
		mut state []u32, tex_data [][]u8, sampler_meta []u32) ! {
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
		for i, tex in tex_data {
			if tex.len == 0 {
				return error('cuda: texture ${i} has zero size')
			}
		}
		if sampler_meta.len % 2 != 0 {
			return error('cuda: sampler metadata must contain filter/address pairs')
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
		if C.cuInit(0) != 0 {
			return error('cuda: cuInit failed')
		}
		mut dev := i32(0)
		if C.cuDeviceGet(&dev, 0) != 0 {
			return error('cuda: no CUDA device')
		}
		mut ctx := voidptr(0)
		mut mod := voidptr(0)
		mut d_state := u64(0)
		mut d_sampler := u64(0)
		mut d_textures := []u64{}
		mut d_buffers := []u64{}
		defer {
			if d_sampler != 0 {
				C.cuMemFree(d_sampler)
			}
			for dptr in d_textures {
				C.cuMemFree(dptr)
			}
			if d_state != 0 {
				C.cuMemFree(d_state)
			}
			for dptr in d_buffers {
				C.cuMemFree(dptr)
			}
			if mod != voidptr(0) {
				C.cuModuleUnload(mod)
			}
			if ctx != voidptr(0) {
				C.cuCtxDestroy(ctx)
			}
		}
		if C.cuCtxCreate(&ctx, 0, dev) != 0 {
			return error('cuda: cuCtxCreate failed')
		}
		if C.cuModuleLoadData(&mod, voidptr(source.str)) != 0 {
			return error('cuda: cuModuleLoadData failed')
		}
		mut func := voidptr(0)
		if C.cuModuleGetFunction(&func, mod, &char(entry.str)) != 0 {
			return error('cuda: function ${entry} unavailable')
		}
		for i, buffer in buffers {
			mut dptr := u64(0)
			if C.cuMemAlloc(&dptr, uint(buffer.len)) != 0 {
				return error('cuda: cuMemAlloc failed for buffer ${i}')
			}
			d_buffers << dptr
			if C.cuMemcpyHtoD(dptr, buffer.data, uint(buffer.len)) != 0 {
				return error('cuda: cuMemcpyHtoD failed for buffer ${i}')
			}
		}
		if C.cuMemAlloc(&d_state, uint(1024 * 4)) != 0 {
			return error('cuda: cuMemAlloc failed for state buffer')
		}
		C.cuMemsetD32(d_state, 0, 1024)
		for i, tex in tex_data {
			mut dptr := u64(0)
			if C.cuMemAlloc(&dptr, uint(tex.len)) != 0 {
				return error('cuda: cuMemAlloc failed for texture ${i}')
			}
			d_textures << dptr
			if C.cuMemcpyHtoD(dptr, tex.data, uint(tex.len)) != 0 {
				return error('cuda: cuMemcpyHtoD failed for texture ${i}')
			}
		}
		if sampler_meta.len > 0 {
			bytes := sampler_meta.len * 4
			if C.cuMemAlloc(&d_sampler, uint(bytes)) != 0 {
				return error('cuda: cuMemAlloc failed for sampler metadata')
			}
			if unsafe { C.cuMemcpyHtoD(d_sampler, voidptr(&sampler_meta[0]), uint(bytes)) } != 0 {
				return error('cuda: cuMemcpyHtoD failed for sampler metadata')
			}
		}
		// Build kernel parameter array: pointers to each device pointer.
		// Taking the address of the device pointer slots requires unsafe.
		mut args := []voidptr{len: d_buffers.len + d_textures.len + 2, init: voidptr(0)}
		for i in 0 .. d_buffers.len {
			unsafe {
				args[i] = voidptr(&d_buffers[i])
			}
		}
		args[d_buffers.len] = voidptr(&d_state)
		for i in 0 .. d_textures.len {
			unsafe {
				args[d_buffers.len + 1 + i] = voidptr(&d_textures[i])
			}
		}
		if d_sampler != 0 {
			unsafe {
				args[d_buffers.len + 1 + d_textures.len] = voidptr(&d_sampler)
			}
		}
		mut t0 := int(threads[0])
		if t0 < 256 {
			t0 = 256
		}
		grid := u32((t0 + 255) / 256)
		if C.cuLaunchKernel(func, grid, 1, 1, 256, 1, 1, 0, voidptr(0),
			&args[0], voidptr(0)) != 0 {
			return error('cuda: cuLaunchKernel failed')
		}
		if C.cuCtxSynchronize() != 0 {
			return error('cuda: cuCtxSynchronize failed')
		}
		// Copy state back.
		unsafe {
			C.cuMemcpyDtoH(voidptr(&state[0]), d_state, uint(1024 * 4))
		}
	}
}
