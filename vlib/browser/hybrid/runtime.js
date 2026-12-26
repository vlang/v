// Browser runtime that connects a V-compiled WASM part, JavaScript glue, and a
// WebGPU compute shader. The WASM module owns a linear memory; JavaScript reads
// and writes it through typed-array views; WebGPU consumes and produces the same
// Float32 data through storage buffers.

let cachedDevice;

// instantiateWasm accepts a Response, ArrayBuffer, or typed array.
export async function instantiateWasm(source, imports = {}) {
	let bytes;
	if (typeof Response !== 'undefined' && source instanceof Response) {
		bytes = await source.arrayBuffer();
	} else if (source instanceof ArrayBuffer) {
		bytes = source;
	} else if (ArrayBuffer.isView(source)) {
		bytes = source.buffer.slice(source.byteOffset, source.byteOffset + source.byteLength);
	} else {
		throw new TypeError('instantiateWasm expects a Response, ArrayBuffer, or typed array');
	}
	const { instance } = await WebAssembly.instantiate(bytes, imports);
	return instance.exports;
}

// loadWasm fetches and instantiates a WASM module.
export async function loadWasm(url, imports = {}) {
	const response = await fetch(url);
	if (!response.ok) {
		throw new Error(`failed to load ${url}: ${response.status} ${response.statusText}`);
	}
	return instantiateWasm(response, imports);
}

// allocBytes reserves memory in the WASM module and returns its pointer.
export function allocBytes(wasm, size) {
	if (typeof wasm.__v_alloc !== 'function') {
		throw new Error('WASM module does not export __v_alloc');
	}
	return wasm.__v_alloc(size);
}

// allocF32 reserves room for `count` 32-bit floats.
export function allocF32(wasm, count) {
	return allocBytes(wasm, count * 4);
}

// writeF32 copies float values into WASM memory at `ptr`.
export function writeF32(wasm, ptr, values) {
	const view = new Float32Array(wasm.memory.buffer, ptr, values.length);
	view.set(values);
}

// readF32 copies float values out of WASM memory at `ptr`.
export function readF32(wasm, ptr, count) {
	return new Float32Array(wasm.memory.buffer, ptr, count).slice();
}

// createGpuDevice returns a cached WebGPU device.
export function createGpuDevice() {
	if (!cachedDevice) {
		cachedDevice = (async () => {
			if (!navigator.gpu) {
				throw new Error('WebGPU is not available in this browser');
			}
			const adapter = await navigator.gpu.requestAdapter();
			if (!adapter) {
				throw new Error('no WebGPU adapter is available');
			}
			const device = await adapter.requestDevice();
			device.lost.then((info) => {
				console.warn('WebGPU device lost:', info.message);
			});
			return device;
		})();
	}
	return cachedDevice;
}

// runCompute runs a WGSL compute shader over a Float32Array and returns the
// readback. Binding 0 is the input storage buffer, binding 1 is the output.
export async function runCompute(device, shaderCode, input, workgroupSize = 64,
	entryPoint = 'main') {
	if (!(input instanceof Float32Array)) {
		throw new TypeError('runCompute input must be a Float32Array');
	}
	if (input.length === 0) {
		return { output: new Float32Array(0), workgroups: 0 };
	}
	const module = device.createShaderModule({ code: shaderCode });
	const pipeline = device.createComputePipeline({
		layout: 'auto',
		compute: { module, entryPoint },
	});
	const byteSize = input.byteLength;
	const inputBuffer = device.createBuffer({
		size: byteSize,
		usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST,
	});
	const outputBuffer = device.createBuffer({
		size: byteSize,
		usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_SRC,
	});
	const stagingBuffer = device.createBuffer({
		size: byteSize,
		usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST,
	});
	device.queue.writeBuffer(inputBuffer, 0, input);
	const bindGroup = device.createBindGroup({
		layout: pipeline.getBindGroupLayout(0),
		entries: [
			{ binding: 0, resource: { buffer: inputBuffer } },
			{ binding: 1, resource: { buffer: outputBuffer } },
		],
	});
	const encoder = device.createCommandEncoder();
	const pass = encoder.beginComputePass();
	pass.setPipeline(pipeline);
	pass.setBindGroup(0, bindGroup);
	const workgroups = Math.ceil(input.length / workgroupSize);
	pass.dispatchWorkgroups(workgroups);
	pass.end();
	encoder.copyBufferToBuffer(outputBuffer, 0, stagingBuffer, 0, byteSize);
	device.queue.submit([encoder.finish()]);
	await stagingBuffer.mapAsync(GPUMapMode.READ);
	const output = new Float32Array(stagingBuffer.getMappedRange().slice(0));
	stagingBuffer.unmap();
	inputBuffer.destroy();
	outputBuffer.destroy();
	stagingBuffer.destroy();
	return { output, workgroups };
}
