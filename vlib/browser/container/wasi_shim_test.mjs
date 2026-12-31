import assert from 'node:assert/strict';
import { createWasi } from './wasi_shim.js';

const memory = new WebAssembly.Memory({ initial: 1 });
const bytes = new Uint8Array(memory.buffer);
const view = new DataView(memory.buffer);
const wasi = createWasi({ files: { sample: 'abc' } });
wasi.setInstance({ exports: { memory } });
const api = wasi.imports;
bytes.set(new TextEncoder().encode('sample'), 32);
view.setUint32(8, 64, true);
view.setUint32(12, 1, true);

function open() {
	assert.equal(api.path_open(3, 0, 32, 6, 0, 0n, 0n, 0, 0), 0);
	return view.getUint32(0, true);
}

function read(fd) {
	assert.equal(api.fd_read(fd, 8, 1, 4), 0);
	return view.getUint32(4, true) === 0 ? '' : String.fromCharCode(bytes[64]);
}

const first = open();
assert.equal(read(first), 'a');
const second = open();
assert.equal(read(second), 'a');
assert.equal(read(first), 'b');
assert.equal(api.fd_seek(first, -1n, 1, 16), 0);
assert.equal(view.getBigUint64(16, true), 1n);
bytes[64] = 'x'.charCodeAt(0);
assert.equal(api.fd_write(first, 8, 1, 4), 0);
assert.equal(read(second), 'x');
assert.equal(api.fd_seek(second, -1n, 2, 16), 0);
assert.equal(read(second), 'c');
assert.equal(api.fd_seek(first, 10n, 0, 16), 0);
assert.equal(read(first), '');
assert.equal(api.fd_seek(first, -11n, 1, 16), 28);
assert.equal(api.fd_seek(first, 0n, 3, 16), 28);
assert.equal(api.fd_seek(first, 0n, 1, 16), 0);
assert.equal(view.getBigUint64(16, true), 10n);
assert.equal(api.fd_close(first), 0);
assert.equal(read(open()), 'a');

const start = BigInt(Date.now()) * 1000000n;
assert.equal(api.clock_time_get(0, 1n, 16), 0);
const realtime = view.getBigUint64(16, true);
assert.ok(realtime >= start && realtime <= BigInt(Date.now()) * 1000000n);
