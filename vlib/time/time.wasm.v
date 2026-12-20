module time

// This file is part of the wasm backend's file family, so every backend
// compiles it. The WASI import and the functions below only exist on wasm32;
// other targets keep the time.c.v implementation.
$if wasm32 {
	// WASI Preview 1 import used by this file. A `WASM.*` declaration carrying
	// `@[wasm_import_namespace]` becomes a real wasm import supplied by the host.
	// Keep each WASI name declared exactly once across the whole build.
	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.clock_time_get(clock_id u32, precision u64, timestamp &u64) int

	// WASI clock ids used here.
	const clock_realtime = u32(0)
	const clock_monotonic = u32(1)

	// wasm_clock_ns reads one clock in nanoseconds, or 0 when the host refuses.
	fn wasm_clock_ns(clock_id u32) u64 {
		mut timestamp := u64(0)
		if WASM.clock_time_get(clock_id, 1, &timestamp) != 0 {
			return 0
		}
		return timestamp
	}

	// unix_now returns the current UNIX time in seconds (UTC).
	pub fn unix_now() i64 {
		return i64(wasm_clock_ns(clock_realtime) / 1_000_000_000)
	}

	// ticks returns the number of milliseconds since the UNIX epoch.
	pub fn ticks() i64 {
		return i64(wasm_clock_ns(clock_realtime) / 1_000_000)
	}

	// sys_mono_now returns monotonic nanoseconds, for measuring elapsed time.
	pub fn sys_mono_now() u64 {
		return wasm_clock_ns(clock_monotonic)
	}
}
