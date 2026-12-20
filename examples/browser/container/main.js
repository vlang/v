const output = document.getElementById('out');

function append(label, value) {
	output.textContent += `${label}: ${value}\n`;
}

const container = VBrowserContainer.createContainer('./container_worker.js', './guest.wasm');
container.on('stdout', (text) => append('stdout', text.trimEnd()));
container.on('stderr', (text) => append('stderr', text.trimEnd()));
container.on('exit', (code) => append('exit', code));
container.on('error', (message) => append('error', message));
container.start(['guest'], ['MODE=browser'], {
	'/data.txt': { base64: btoa('hello from the in-memory VFS') },
});

setTimeout(() => {
	append('control', 'stopping worker');
	container.stop();
}, 3000);
