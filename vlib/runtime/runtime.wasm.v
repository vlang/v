module runtime

// This file is part of the wasm backend's file family, so every backend
// compiles it. The definition below only exists on wasm32; other targets keep
// the runtime_nix.c.v and runtime_windows.c.v implementations.
//
// The C backend also compiles this file for `-os wasm32_emscripten`, where
// `wasm32` is true as well. The C build keeps the runtime_nix.c.v definition
// of `nr_cpus` and drops this same-named one.
$if wasm32 {
	// nr_cpus returns the number of virtual CPU cores found on the system.
	// WASI has no CPU-count syscall, so report a single core.
	pub fn nr_cpus() int {
		return 1
	}
}
