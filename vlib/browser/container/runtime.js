// Main-thread controller for a WASI container worker.
// Load this classic script before the V-generated application script.

(function (global) {
	function createContainer(workerUrl, wasmUrl) {
		const worker = new Worker(workerUrl, { type: 'module' });
		const listeners = { stdout: [], stderr: [], exit: [], error: [] };
		worker.onmessage = (event) => {
			const message = event.data;
			const callbacks = listeners[message.type] ?? [];
			const value = message.type === 'exit'
				? message.code
				: message.type === 'error' ? message.message : message.data;
			for (const callback of callbacks) {
				callback(value);
			}
		};
		worker.onerror = (event) => {
			for (const callback of listeners.error) {
				callback(event.message);
			}
		};
		const controller = {
			worker,
			wasmUrl,
			on(type, callback) {
				(listeners[type] ??= []).push(callback);
				return controller;
			},
			start(args = [], env = [], files = {}) {
				worker.postMessage({ type: 'start', wasmUrl, args, env, files });
				return controller;
			},
			write(text) {
				worker.postMessage({ type: 'stdin', data: String(text) });
				return controller;
			},
			stop() {
				worker.terminate();
				return controller;
			},
		};
		return controller;
	}

	global.VBrowserContainer = { createContainer };
})(globalThis);
