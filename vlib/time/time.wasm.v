module time

// This file is part of the wasm backend's file family, so every backend
// compiles it. The WASI import and the functions below only exist on wasm32;
// other targets keep the time.c.v implementation.
//
// The C backend also compiles this file for `-os wasm32_emscripten`, where
// `wasm32` is true as well. The C build keeps the time.c.v/time_nix.c.v
// definitions of the public functions below and drops these same-named ones,
// so clock_time_get and poll_oneoff are called directly in each of them: a
// separate helper has no C counterpart, and a C build would emit its body with
// an unresolved `WASM` call.
$if wasm32 {
	// WASI Preview 1 import used by this file. A `WASM.*` declaration carrying
	// `@[wasm_import_namespace]` becomes a real wasm import supplied by the host.
	// Keep each WASI name declared exactly once across the whole build.
	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.clock_time_get(clock_id u32, precision u64, timestamp &u64) int

	@[wasm_import_namespace: 'wasi_snapshot_preview1']
	fn WASM.poll_oneoff(in &u8, out &u8, nsubscriptions u32, nevents &u32) int

	// WASI clock ids used here.
	const clock_realtime = u32(0)
	const clock_monotonic = u32(1)

	// unix_now returns the current UNIX time in seconds (UTC).
	pub fn unix_now() i64 {
		mut timestamp := u64(0)
		if WASM.clock_time_get(clock_realtime, 1, &timestamp) != 0 {
			return 0
		}
		return i64(timestamp / 1_000_000_000)
	}

	// ticks returns the number of milliseconds since the UNIX epoch.
	pub fn ticks() i64 {
		mut timestamp := u64(0)
		if WASM.clock_time_get(clock_realtime, 1, &timestamp) != 0 {
			return 0
		}
		return i64(timestamp / 1_000_000)
	}

	// sys_mono_now returns monotonic nanoseconds, for measuring elapsed time.
	pub fn sys_mono_now() u64 {
		mut timestamp := u64(0)
		if WASM.clock_time_get(clock_monotonic, 1, &timestamp) != 0 {
			return 0
		}
		return timestamp
	}

	// sleep suspends the calling thread for the given duration.
	pub fn sleep(duration Duration) {
		ns := duration.nanoseconds()
		if ns <= 0 {
			return
		}
		// WASI subscription layout: userdata u64, type u8, then the clock
		// payload at offset 16 (id u32, timeout u64, precision u64, flags u16).
		// Type 0 selects a clock, id 1 is monotonic, and flags 0 means the
		// timeout is relative to now. An event is 32 bytes.
		mut subscription := []u8{len: 48}
		put_u32(mut subscription, 16, clock_monotonic)
		put_u64(mut subscription, 24, u64(ns))
		mut events := []u8{len: 32}
		mut nevents := u32(0)
		WASM.poll_oneoff(unsafe { &subscription[0] }, unsafe { &events[0] }, 1, &nevents)
	}

	// put_u32 stores a little-endian u32 at offset in buf.
	fn put_u32(mut buf []u8, offset int, value u32) {
		for i in 0 .. 4 {
			buf[offset + i] = u8(value >> (i * 8))
		}
	}

	// put_u64 stores a little-endian u64 at offset in buf.
	fn put_u64(mut buf []u8, offset int, value u64) {
		for i in 0 .. 8 {
			buf[offset + i] = u8(value >> (i * 8))
		}
	}
}
