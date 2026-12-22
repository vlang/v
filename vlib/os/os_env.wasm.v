module os

// This file is part of the wasm backend's file family, so every backend
// compiles it. The WASI imports and the functions below only exist on wasm32;
// other targets keep the os.c.v implementation.
//
// The C backend also compiles this file for `-os wasm32_emscripten`, where
// `wasm32` is true as well. The C build keeps the environment.c.v definitions
// of the public functions below and drops these same-named ones, so
// environ_sizes_get and environ_get are called directly in environ and
// getenv_opt: a separate helper has no C counterpart, and a C build would emit
// its body with an unresolved `WASM` call. wasm_index_byte is plain V.
$if wasm32 {
	// WASI Preview 1 imports used by this file. A `WASM.*` declaration carrying
	// `@[wasm_import_namespace]` becomes a real wasm import supplied by the host.
	// Keep each WASI name declared exactly once across the whole build.
	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.environ_sizes_get(count &u32, buf_size &u32) int

	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.environ_get(envv &u32, env_buf &u8) int

	// wasm_index_byte returns the index of `needle` in `s`, or -1.
	// string.index is not lowered for runtime strings by the wasm backend yet,
	// so the byte scan is spelled out here.
	fn wasm_index_byte(s string, needle u8) int {
		for i in 0 .. s.len {
			if s[i] == needle {
				return i
			}
		}
		return -1
	}

	// environ returns the environment variables of the process.
	pub fn environ() map[string]string {
		mut envs := map[string]string{}
		mut count := u32(0)
		mut buf_size := u32(0)
		if WASM.environ_sizes_get(&count, &buf_size) != 0 || count == 0 {
			return envs
		}
		mut pointers := []u32{len: int(count)}
		mut buffer := []u8{len: int(buf_size)}
		if WASM.environ_get(unsafe { &pointers[0] }, unsafe { &buffer[0] }) != 0 {
			return envs
		}
		base := unsafe { u32(&buffer[0]) }
		for i in 0 .. int(count) {
			start := int(pointers[i] - base)
			mut end := start
			for end < buffer.len && buffer[end] != 0 {
				end++
			}
			entry := buffer[start..end].bytestr()
			idx := wasm_index_byte(entry, `=`)
			if idx > 0 {
				envs[entry[..idx]] = entry[idx + 1..]
			}
		}
		return envs
	}

	// getenv_opt returns the value of the environment variable `key`, if set.
	pub fn getenv_opt(key string) ?string {
		mut count := u32(0)
		mut buf_size := u32(0)
		if WASM.environ_sizes_get(&count, &buf_size) != 0 || count == 0 {
			return none
		}
		mut pointers := []u32{len: int(count)}
		mut buffer := []u8{len: int(buf_size)}
		if WASM.environ_get(unsafe { &pointers[0] }, unsafe { &buffer[0] }) != 0 {
			return none
		}
		base := unsafe { u32(&buffer[0]) }
		for i in 0 .. int(count) {
			start := int(pointers[i] - base)
			// The entry must be `key=...`; compare the name byte by byte.
			if start + key.len >= buffer.len || buffer[start + key.len] != `=` {
				continue
			}
			mut same := true
			for j in 0 .. key.len {
				if buffer[start + j] != key[j] {
					same = false
					break
				}
			}
			if !same {
				continue
			}
			value_start := start + key.len + 1
			mut end := value_start
			for end < buffer.len && buffer[end] != 0 {
				end++
			}
			return buffer[value_start..end].bytestr()
		}
		return none
	}

	// getenv returns the value of the environment variable `key`, or ''.
	pub fn getenv(key string) string {
		return getenv_opt(key) or { '' }
	}

	// setenv cannot change a WASI Preview 1 environment; it reports failure.
	pub fn setenv(name string, value string, overwrite bool) int {
		_ = name
		_ = value
		_ = overwrite
		return -1
	}

	// unsetenv cannot change a WASI Preview 1 environment; it reports failure.
	pub fn unsetenv(name string) int {
		_ = name
		return -1
	}
}
