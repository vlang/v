module os

// This file is part of the wasm backend's file family, so every backend
// compiles it. The WASI import and the readers below only exist on wasm32;
// other targets keep the os.c.v implementations.
//
// The C backend also compiles this file for `-os wasm32_emscripten`, where
// `wasm32` is true as well, and the wasm backend uses that same target, so
// `$if` cannot tell the two apart. The C build keeps the os.c.v definitions of
// the public readers below instead, and drops these same-named ones. That is
// why fd_read is called directly in each reader: a separate helper has no C
// counterpart, so a C build would emit its body with an unresolved `WASM` call.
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

	// get_raw_line returns a one-line string from stdin along with `\n` if there
	// is any. It reads one byte at a time, so stdin is not consumed past the line.
	pub fn get_raw_line() string {
		mut line := []u8{cap: 128}
		mut ch := u8(0)
		mut iovec := WasmIovec{
			buf: &ch
			len: 1
		}
		for {
			mut nread := u32(0)
			if WASM.fd_read(0, &iovec, 1, &nread) != 0 || nread != 1 {
				break
			}
			line << ch
			if ch == `\n` {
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
		mut iovec := WasmIovec{
			buf: unsafe { &buf[0] }
			len: u32(buf.len)
		}
		for {
			mut nread := u32(0)
			if WASM.fd_read(0, &iovec, 1, &nread) != 0 || nread == 0 || nread > u32(buf.len) {
				break
			}
			result << buf[..int(nread)]
		}
		return result
	}

	// flush is a no-op on WASI: stdout is written directly through fd_write.
	pub fn flush() {}
}
