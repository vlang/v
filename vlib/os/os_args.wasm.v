module os

// This file is part of the wasm backend's file family, so every backend
// compiles it. The WASI imports and `args` below only exist on wasm32; other
// targets keep the os.c.v implementation.
$if wasm32 {
	// WASI Preview 1 imports used by this file. A `WASM.*` declaration carrying
	// `@[wasm_import_namespace]` becomes a real wasm import supplied by the host.
	// Keep each WASI name declared exactly once across the whole build: the SSA
	// symbol is the declaration name, independent of the declaring module.
	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.args_sizes_get(argc &u32, argv_buf_size &u32) int

	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.args_get(argv &u32, argv_buf &u8) int

	// startup_arguments returns the process arguments the WASI host provides,
	// including the program name as the first element.
	fn startup_arguments() []string {
		mut argc := u32(0)
		mut buf_size := u32(0)
		if WASM.args_sizes_get(&argc, &buf_size) != 0 || argc == 0 {
			return []
		}
		mut pointers := []u32{len: int(argc)}
		mut buffer := []u8{len: int(buf_size)}
		if WASM.args_get(unsafe { &pointers[0] }, unsafe { &buffer[0] }) != 0 {
			return []
		}
		base := unsafe { u32(&buffer[0]) }
		mut result := []string{cap: int(argc)}
		for i in 0 .. int(argc) {
			start := int(pointers[i] - base)
			mut end := start
			for end < buffer.len && buffer[end] != 0 {
				end++
			}
			result << buffer[start..end].bytestr()
		}
		return result
	}

	// args holds the command line, the program name first.
	pub const args = startup_arguments()
}
