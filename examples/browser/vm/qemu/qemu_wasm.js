// Concrete QEMU-WASM backend for browser.virtual.
//
// The page must load xterm.js, xterm-pty, and the Emscripten loader scripts
// that place the kernel, initrd, and disk in Module's virtual filesystem.
// `globalThis.Module` is configured by the page before those scripts run.
(function (global) {
	function textOf(data) {
		return typeof data === 'string' ? data : new TextDecoder().decode(data);
	}

	function create(options) {
		const listeners = { 'serial0-output-byte': [] };
		const term = new Terminal();
		term.open(options.screen_container);
		const { master, slave } = openpty();
		term.loadAddon(master);
		const originalWrite = term.write.bind(term);
		let started = false;
		let initPromise = null;

		term.write = (data, callback) => {
			const bytes = typeof data === 'string' ? new TextEncoder().encode(data) : data;
			for (const byte of bytes) {
				for (const listener of listeners['serial0-output-byte']) listener(byte);
			}
			originalWrite(data, callback);
		};

		const Module = global.Module;
		Module.pty = slave;
		if (options.qemu_args && options.qemu_args.length) {
			Module.arguments = options.qemu_args.slice();
		} else {
			Module.arguments = [
				'-nographic',
				'-M', options.machine || 'pc',
				'-m', `${options.memory_mb || 128}M`,
				'-accel', 'tcg,tb-size=500',
			];
			if (options.bios_url) Module.arguments.push('-L', options.bios_url);
			if (options.kernel_url) Module.arguments.push('-kernel', options.kernel_url);
			if (options.initrd_url) Module.arguments.push('-initrd', options.initrd_url);
			if (options.disk_url) {
				if ((options.disk_kind || 'cdrom') === 'cdrom') {
					Module.arguments.push('-cdrom', options.disk_url);
				} else {
					Module.arguments.push('-drive', `id=disk,file=${options.disk_url},format=raw,if=none`,
						'-device', 'virtio-blk-pci,drive=disk');
				}
			}
			if (options.cmdline) Module.arguments.push('-append', options.cmdline);
			Module.arguments.push('-nic', 'none');
		}

		function start() {
			if (initPromise) return initPromise;
			initPromise = (async () => {
				// The page can preload extra files into Module's filesystem.
				if (global.QEMU_PREPARE) await global.QEMU_PREPARE(Module);
				const mod = await import(options.module_url || './out.js');
				const instance = await mod.default(Module);
				const oldPoll = Module.TTY.stream_ops.poll;
				const pty = Module.pty;
				Module.TTY.stream_ops.poll = function (stream, timeout) {
					if (!pty.readable) {
						return (pty.readable ? 1 : 0) | (pty.writable ? 4 : 0);
					}
					return oldPoll.call(stream, timeout);
				};
				return instance;
			})();
			return initPromise;
		}

		function sendInput(text) {
			// The guest terminal is line-buffered, so the pty line discipline is
			// the reliable input path; xterm paste can add bracketed-paste codes.
			Module.pty.ldisc.writeFromLower(text);
		}

		const handle = {
			run() {
				started = true;
				return start();
			},
			stop() {
				// Ctrl-A x exits QEMU's -nographic mux; the newline releases
				// the line from the pty's canonical buffer.
				if (started) sendInput('\x01x\n');
			},
			restart() {
				if (!started) return;
				sendInput('\x01c\n');
				sendInput('system_reset\n');
				sendInput('\x01c\n');
			},
			destroy() {
				handle.stop();
				term.dispose();
			},
			keyboard_send_scancodes(_codes) {
				// A serial console has no scancode input path.
			},
			serial0_send(text) {
				sendInput(text);
			},
			add_listener(name, callback) {
				(listeners[name] ||= []).push(callback);
			},
			save_state() {
				return Promise.reject(new Error('qemu_wasm: save_state is not supported'));
			},
			restore_state(_state) {
				throw new Error('qemu_wasm: restore_state is not supported');
			},
		};
		return handle;
	}

	global.QemuWasm = { create };
})(globalThis);
