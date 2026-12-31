import {
	allocF32,
	createGpuDevice,
	loadWasm,
	readF32,
	runCompute,
	writeF32,
} from './runtime.js';

const COUNT = 16;
const output = document.getElementById('out');

function show(label, value) {
	output.textContent += `${label}: ${value}\n`;
}

try {
	const wasm = await loadWasm('./part.wasm');
	const ptr = allocF32(wasm, COUNT);
	wasm.fill(ptr, COUNT, 1);
	const input = readF32(wasm, ptr, COUNT);
	show('wasm input', Array.from(input).join(', '));

	const device = await createGpuDevice();
	const shader = await (await fetch('./square.wgsl')).text();
	const { output: gpuOutput, workgroups } = await runCompute(device, shader, input, 64);

	writeF32(wasm, ptr, gpuOutput);
	const sum = wasm.checksum(ptr, COUNT);
	show('webgpu output', Array.from(gpuOutput).join(', '));
	show('workgroups', workgroups);
	show('wasm checksum', sum);
} catch (err) {
	output.textContent = `error: ${err.message}`;
	console.error(err);
}
