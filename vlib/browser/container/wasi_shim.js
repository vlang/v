// Minimal WASI Preview 1 shim for the browser container runtime.
// It supports stdio, args, env, clocks, randomness, and a small in-memory
// filesystem. It is intentionally not a complete WASI implementation.

export class WasiExit extends Error {
	constructor(code) {
		super(`WASI exit ${code}`);
		this.code = code;
	}
}

const ESUCCESS = 0;
const EBADF = 8;
const EFBIG = 22;
const EINVAL = 28;
const ENOENT = 44;
const ENOSYS = 52;
const ENOTDIR = 54;

const FILETYPE_CHARACTER_DEVICE = 2;
const FILETYPE_DIRECTORY = 3;
const FILETYPE_REGULAR_FILE = 4;

const OFLAGS_CREAT = 1;
const OFLAGS_DIRECTORY = 2;
const OFLAGS_TRUNC = 8;

const ALL_RIGHTS = 0xffffffffffffffffn;

function concat(chunks) {
	const total = chunks.reduce((n, c) => n + c.length, 0);
	const out = new Uint8Array(total);
	let offset = 0;
	for (const chunk of chunks) {
		out.set(chunk, offset);
		offset += chunk.length;
	}
	return out;
}

function decodeBase64(text) {
	const binary = atob(text);
	const out = new Uint8Array(binary.length);
	for (let i = 0; i < binary.length; i++) out[i] = binary.charCodeAt(i);
	return out;
}

function normalize(path) {
	const parts = [];
	for (const part of String(path).replaceAll('\\', '/').split('/')) {
		if (part === '' || part === '.') continue;
		if (part === '..') parts.pop();
		else parts.push(part);
	}
	return '/' + parts.join('/');
}

// createWasi returns { imports, setInstance, writeStdin }.
export function createWasi(options = {}) {
	const args = options.args ?? [];
	const env = options.env ?? [];
	const onStdout = options.onStdout ?? (() => {});
	const onStderr = options.onStderr ?? (() => {});
	const encoder = new TextEncoder();
	const decoder = new TextDecoder();
	let instance = null;
	let stdin = new Uint8Array(0);
	let nextFd = 4;
	const fds = new Map();
	const files = new Map();

	fds.set(0, { kind: 'stdin' });
	fds.set(1, { kind: 'stdout' });
	fds.set(2, { kind: 'stderr' });
	fds.set(3, { kind: 'preopen', path: '/' });

	for (const [path, value] of Object.entries(options.files ?? {})) {
		let data;
		if (typeof value === 'string') data = encoder.encode(value);
		else if (value && typeof value === 'object' && typeof value.base64 === 'string') data = decodeBase64(value.base64);
		else data = new Uint8Array(value);
		files.set(normalize(path), { data });
	}

	const memory = () => {
		if (!instance) throw new Error('WASI instance is not set');
		return instance.exports.memory;
	};
	const view = () => new DataView(memory().buffer);
	const bytes = () => new Uint8Array(memory().buffer);
	const readString = (ptr, len) => decoder.decode(bytes().slice(ptr, ptr + len));
	const writeU32 = (ptr, value) => view().setUint32(ptr, value >>> 0, true);
	const writeU64 = (ptr, value) => view().setBigUint64(ptr, BigInt(value), true);
	const writeU16 = (ptr, value) => view().setUint16(ptr, value & 0xffff, true);

	function writeFile(entry, data) {
		if (data.length === 0) return ESUCCESS;
		const file = entry.file;
		const end = entry.offset + data.length;
		if (end > file.data.length) {
			let grown;
			try {
				grown = new Uint8Array(end);
			} catch (err) {
				if (err instanceof RangeError) return EFBIG;
				throw err;
			}
			grown.set(file.data);
			file.data = grown;
		}
		file.data.set(data, entry.offset);
		entry.offset = end;
		return ESUCCESS;
	}

	function fd_write(fd, iovs, iovsLen, nwritten) {
		const chunks = [];
		for (let i = 0; i < iovsLen; i++) {
			const ptr = view().getUint32(iovs + i * 8, true);
			const len = view().getUint32(iovs + i * 8 + 4, true);
			chunks.push(bytes().slice(ptr, ptr + len));
		}
		const data = concat(chunks);
		if (fd === 1) onStdout(decoder.decode(data));
		else if (fd === 2) onStderr(decoder.decode(data));
		else {
			const entry = fds.get(fd);
			if (!entry || entry.kind !== 'file') return EBADF;
			const result = writeFile(entry, data);
			if (result !== ESUCCESS) return result;
		}
		writeU32(nwritten, data.length);
		return ESUCCESS;
	}

	function fd_read(fd, iovs, iovsLen, nread) {
		let total = 0;
		for (let i = 0; i < iovsLen; i++) {
			const ptr = view().getUint32(iovs + i * 8, true);
			const len = view().getUint32(iovs + i * 8 + 4, true);
			let chunk = new Uint8Array(0);
			if (fd === 0) {
				const take = Math.min(len, stdin.length);
				chunk = stdin.slice(0, take);
				stdin = stdin.slice(take);
			} else {
				const entry = fds.get(fd);
				if (!entry || entry.kind !== 'file') return EBADF;
				const file = entry.file;
				const take = Math.min(len, Math.max(0, file.data.length - entry.offset));
				chunk = file.data.slice(entry.offset, entry.offset + take);
				entry.offset += take;
			}
			bytes().set(chunk, ptr);
			total += chunk.length;
		}
		writeU32(nread, total);
		return ESUCCESS;
	}

	function args_sizes_get(argc, argvBufSize) {
		writeU32(argc, args.length);
		writeU32(argvBufSize, args.reduce((n, a) => n + encoder.encode(a).length + 1, 0));
		return ESUCCESS;
	}

	function args_get(argv, argvBuf) {
		let offset = argvBuf;
		for (let i = 0; i < args.length; i++) {
			const encoded = encoder.encode(args[i]);
			writeU32(argv + i * 4, offset);
			bytes().set(encoded, offset);
			offset += encoded.length;
			bytes()[offset++] = 0;
		}
		return ESUCCESS;
	}

	function environ_sizes_get(count, bufSize) {
		writeU32(count, env.length);
		writeU32(bufSize, env.reduce((n, e) => n + encoder.encode(e).length + 1, 0));
		return ESUCCESS;
	}

	function environ_get(environ, environBuf) {
		let offset = environBuf;
		for (let i = 0; i < env.length; i++) {
			const encoded = encoder.encode(env[i]);
			writeU32(environ + i * 4, offset);
			bytes().set(encoded, offset);
			offset += encoded.length;
			bytes()[offset++] = 0;
		}
		return ESUCCESS;
	}

	function clock_time_get(id, _precision, timePtr) {
		if (id === 0) writeU64(timePtr, BigInt(Date.now()) * 1000000n);
		else if (id === 1) writeU64(timePtr, Math.floor(performance.now() * 1e6));
		else return id === 2 || id === 3 ? ENOSYS : EINVAL;
		return ESUCCESS;
	}

	function random_get(buf, len) {
		crypto.getRandomValues(bytes().subarray(buf, buf + len));
		return ESUCCESS;
	}

	function proc_exit(code) {
		throw new WasiExit(code);
	}

	function fd_fdstat_get(fd, statPtr) {
		const entry = fds.get(fd);
		if (!entry) return EBADF;
		const filetype = entry.kind === 'file'
			? FILETYPE_REGULAR_FILE
			: entry.kind === 'preopen' ? FILETYPE_DIRECTORY : FILETYPE_CHARACTER_DEVICE;
		view().setUint8(statPtr, filetype);
		writeU16(statPtr + 2, 0);
		writeU64(statPtr + 8, ALL_RIGHTS);
		writeU64(statPtr + 16, ALL_RIGHTS);
		return ESUCCESS;
	}

	function fd_close(fd) {
		if (fd <= 2 || fd === 3) return ESUCCESS;
		return fds.delete(fd) ? ESUCCESS : EBADF;
	}

	function fd_seek(fd, offset, whence, newOffsetPtr) {
		const entry = fds.get(fd);
		if (!entry || entry.kind !== 'file') return EBADF;
		let base;
		switch (whence) {
			case 0: base = 0; break;
			case 1: base = entry.offset; break;
			case 2: base = entry.file.data.length; break;
			default: return EINVAL;
		}
		const position = BigInt(base) + BigInt(offset);
		if (position < 0n || position > BigInt(Number.MAX_SAFE_INTEGER)) return EINVAL;
		entry.offset = Number(position);
		writeU64(newOffsetPtr, position);
		return ESUCCESS;
	}

	function fd_prestat_get(fd, ptr) {
		const entry = fds.get(fd);
		if (!entry || entry.kind !== 'preopen') return EBADF;
		view().setUint8(ptr, 0);
		writeU32(ptr + 4, encoder.encode(entry.path).length);
		return ESUCCESS;
	}

	function fd_prestat_dir_name(fd, pathPtr, pathLen) {
		const entry = fds.get(fd);
		if (!entry || entry.kind !== 'preopen') return EBADF;
		const path = encoder.encode(entry.path).slice(0, pathLen);
		bytes().set(path, pathPtr);
		return ESUCCESS;
	}

	function path_open(_dirfd, _dirflags, pathPtr, pathLen, oflags, _rightsBase,
		_rightsInheriting, _fdflags, openedFdPtr) {
		const path = normalize(readString(pathPtr, pathLen));
		let file = files.get(path);
		if (!file) {
			if ((oflags & OFLAGS_CREAT) === 0) return ENOENT;
			file = { data: new Uint8Array(0) };
			files.set(path, file);
		}
		if ((oflags & OFLAGS_DIRECTORY) !== 0) return ENOTDIR;
		if ((oflags & OFLAGS_TRUNC) !== 0) file.data = new Uint8Array(0);
		const fd = nextFd++;
		fds.set(fd, { kind: 'file', file, path, offset: 0 });
		writeU32(openedFdPtr, fd);
		return ESUCCESS;
	}

	function fd_fdstat_set_flags(_fd, _flags) {
		return ESUCCESS;
	}

	function fd_sync(_fd) {
		return ESUCCESS;
	}

	function poll_oneoff(_in, _out, _nsubscriptions, _nevents) {
		return ENOSYS;
	}

	function sched_yield() {
		return ESUCCESS;
	}

	function proc_raise(_sig) {
		return EINVAL;
	}

	const imports = {
		fd_write,
		fd_read,
		args_sizes_get,
		args_get,
		environ_sizes_get,
		environ_get,
		clock_time_get,
		random_get,
		proc_exit,
		fd_fdstat_get,
		fd_close,
		fd_seek,
		fd_prestat_get,
		fd_prestat_dir_name,
		path_open,
		fd_fdstat_set_flags,
		fd_sync,
		poll_oneoff,
		sched_yield,
		proc_raise,
	};

	return {
		imports,
		files,
		setInstance(value) {
			instance = value;
		},
		writeStdin(text) {
			stdin = concat([stdin, encoder.encode(String(text))]);
		},
	};
}
