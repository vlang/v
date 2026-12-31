const output = document.getElementById('out');

function append(label, value) {
	output.textContent += `${label}: ${value}\n`;
}

function run(name, wasmUrl, files) {
	const container = VBrowserContainer.createContainer('./container_worker.js', wasmUrl);
	container.on('stdout', (text) => append(`${name} stdout`, text.trimEnd()));
	container.on('stderr', (text) => append(`${name} stderr`, text.trimEnd()));
	container.on('exit', (code) => append(`${name} exit`, code));
	container.on('error', (message) => append(`${name} error`, message));
	container.start([name], ['MODE=browser'], files);
	return container;
}

const host = run('host', './guest.wasm', { '/data.txt': 'hello from the in-memory VFS' });
const files = run('files', './file_guest.wasm', {
	'/data.txt': { base64: btoa('read through WASI path_open + fd_read') },
});

setTimeout(() => {
	append('control', 'stopping workers');
	host.stop();
	files.stop();
}, 3000);
