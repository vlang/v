import { WasiExit, createWasi } from './wasi_shim.js';

let wasi = null;

function post(type, payload = {}) {
	self.postMessage({ type, ...payload });
}

async function start(message) {
	wasi = createWasi({
		args: message.args ?? [],
		env: message.env ?? [],
		files: message.files ?? {},
		onStdout: (data) => post('stdout', { data }),
		onStderr: (data) => post('stderr', { data }),
	});
	const imports = {
		wasi_snapshot_preview1: wasi.imports,
		browser: {
			host_seed: () => 42,
		},
	};
	const response = await fetch(message.wasmUrl);
	if (!response.ok) {
		throw new Error(`failed to load ${message.wasmUrl}: ${response.status}`);
	}
	let instance;
	try {
		const result = await WebAssembly.instantiateStreaming(response.clone(), imports);
		instance = result.instance;
	} catch (_) {
		const result = await WebAssembly.instantiate(await response.arrayBuffer(), imports);
		instance = result.instance;
	}
	wasi.setInstance(instance);
	const entry = instance.exports._start ?? instance.exports.main;
	if (typeof entry !== 'function') {
		throw new Error('WASM module exports neither _start nor main');
	}
	try {
		entry();
		post('exit', { code: 0 });
	} catch (err) {
		if (err instanceof WasiExit) {
			post('exit', { code: err.code });
		} else {
			throw err;
		}
	}
}

self.onmessage = async (event) => {
	const message = event.data;
	try {
		if (message.type === 'start') {
			await start(message);
		} else if (message.type === 'stdin') {
			if (wasi) wasi.writeStdin(message.data);
		} else if (message.type === 'stop') {
			self.close();
		}
	} catch (err) {
		post('error', { message: String((err && err.stack) || err) });
	}
};
