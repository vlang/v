module os

// This file is part of the wasm backend's file family, so every backend
// compiles it. The WASI import and the readers below only exist on wasm32;
// other targets keep the os.c.v implementations.
$if wasm32 {
	// WASI Preview 1 imports used by this file. A `WASM.*` declaration carrying
	// `@[wasm_import_namespace]` becomes a real wasm import supplied by the host.
	// Keep each WASI name declared exactly once across the whole build: the SSA
	// symbol is the declaration name, independent of the declaring module.
	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.fd_read(fd int, iovs voidptr, iovs_len int, nread &u32) int

	// WasmIovec is the WASI ciovec layout expected by fd_read.
	struct WasmIovec {
		buf &u8
		len u32
	}

	// wasm_read reads at most buf.len bytes from fd into buf and returns the
	// number of bytes read; 0 means end of input or an error.
	fn wasm_read(fd int, mut buf []u8) int {
		if buf.len == 0 {
			return 0
		}
		mut iovec := WasmIovec{
			buf: unsafe { &buf[0] }
			len: u32(buf.len)
		}
		mut nread := u32(0)
		errno := WASM.fd_read(fd, &iovec, 1, &nread)
		if errno != 0 || nread > u32(buf.len) {
			return 0
		}
		return int(nread)
	}

	// get_raw_line returns a one-line string from stdin along with `\n` if there
	// is any. It reads one byte at a time, so stdin is not consumed past the line.
	pub fn get_raw_line() string {
		mut line := []u8{cap: 128}
		mut ch := []u8{len: 1}
		for {
			if wasm_read(0, mut ch) <= 0 {
				break
			}
			line << ch[0]
			if ch[0] == `\n` {
				break
			}
		}
		return line.bytestr()
	}

	// get_raw_stdin reads all bytes from stdin until end of input, preserving
	// newlines and NUL bytes.
	pub fn get_raw_stdin() []u8 {
		mut result := []u8{}
		mut buf := []u8{len: 4096}
		for {
			n := wasm_read(0, mut buf)
			if n <= 0 {
				break
			}
			result << buf[..n]
		}
		return result
	}

	// flush is a no-op on WASI: stdout is written directly through fd_write.
	pub fn flush() {}
}
