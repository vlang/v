import fs from 'node:fs';
import { allocF32, instantiateWasm, readF32 } from './dist/runtime.js';

const wasm = await instantiateWasm(fs.readFileSync(new URL('./dist/part.wasm', import.meta.url)));
const count = 8;
const ptr = allocF32(wasm, count);
wasm.fill(ptr, count, 3);
const values = Array.from(readF32(wasm, ptr, count));
const expected = Array.from({ length: count }, (_, i) => 3 + i);
if (JSON.stringify(values) !== JSON.stringify(expected)) {
	throw new Error(`unexpected values: ${values}`);
}
const sum = wasm.checksum(ptr, count);
if (sum !== expected.reduce((a, b) => a + b, 0)) {
	throw new Error(`unexpected checksum: ${sum}`);
}
console.log('WASM buffer ABI ok:', values.join(', '), 'sum', sum);
