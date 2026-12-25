// Delta debugging: shrink a crashing input while it still crashes. The crash
// predicate is injected, so the algorithm is testable without a harness or a
// fuzzer.
module vfuzzlib

import os
import time

// ddmin returns a 1-minimal input: no chunk can be removed while is_crash still
// holds. It first tries to remove one chunk, then to keep only one chunk, and
// doubles the number of chunks when neither works. The empty input is checked
// last, because a harness that crashes on empty input is a valid reduction.
pub fn ddmin(data []u8, is_crash fn ([]u8) bool) []u8 {
	mut current := data.clone()
	if current.len == 0 {
		return current
	}
	mut chunks := 2
	for current.len >= 2 {
		mut reduced := false
		for index in 0 .. chunks {
			start := index * current.len / chunks
			end := (index + 1) * current.len / chunks
			mut candidate := []u8{cap: current.len - (end - start)}
			for i in 0 .. start {
				candidate << current[i]
			}
			for i in end .. current.len {
				candidate << current[i]
			}
			if is_crash(candidate) {
				current = candidate.clone()
				chunks = if chunks - 1 < 2 { 2 } else { chunks - 1 }
				reduced = true
				break
			}
		}
		if reduced {
			continue
		}
		if chunks < current.len {
			for index in 0 .. chunks {
				start := index * current.len / chunks
				end := (index + 1) * current.len / chunks
				mut candidate := current[start..end].clone()
				if is_crash(candidate) {
					current = candidate.clone()
					chunks = 2
					reduced = true
					break
				}
			}
		}
		if reduced {
			continue
		}
		if chunks >= current.len {
			break
		}
		chunks = if chunks * 2 > current.len { current.len } else { chunks * 2 }
	}
	if is_crash([]u8{}) {
		return []u8{}
	}
	return current
}

// MinimizeResult reports what minimize_crash did.
pub struct MinimizeResult {
pub:
	original_size  int
	minimized_size int
	output_path    string
}

// minimize_crash shrinks one crash file. It refuses to work when the input does
// not crash the harness, because ddmin would then have nothing to preserve.
pub fn minimize_crash(harness string, crashfile string, timeout_s int, vflags string) !MinimizeResult {
	if !os.is_file(crashfile) {
		return error('crash file not found: `${crashfile}`')
	}
	original := os.read_bytes(crashfile)!
	exe := build_harness(harness, os.join_path(default_out(harness), 'build'), vflags, false)!
	initial := run_with_timeout([exe, crashfile], timeout_s)
	if initial.timed_out || initial.code == 0 {
		return error('the crash in `${crashfile}` is not reproducible; refusing to minimize')
	}
	work_dir := os.join_path(os.vtmp_dir(), 'vfuzz_minimize_${os.getpid()}_${time.now().unix()}')
	os.mkdir_all(work_dir)!
	defer {
		os.rmdir_all(work_dir) or {}
	}
	candidate_path := os.join_path(work_dir, 'candidate')
	predicate := fn [exe, candidate_path, timeout_s] (candidate []u8) bool {
		os.write_bytes(candidate_path, candidate) or { return false }
		res := run_with_timeout([exe, candidate_path], timeout_s)
		return !res.timed_out && res.code != 0
	}
	minimized := ddmin(original, predicate)
	output_path := crashfile + '.min'
	os.write_bytes(output_path, minimized)!
	return MinimizeResult{
		original_size:  original.len
		minimized_size: minimized.len
		output_path:    output_path
	}
}

fn cmd_minimize(args []string) int {
	parsed := parse_args(args, ['timeout', 'vflags'], []) or { return fail(err.msg()) }
	if parsed.positionals.len < 2 {
		return fail('usage: vfuzz minimize <harness.v> <crashfile>')
	}
	timeout_s := int_option(parsed, 'timeout', 10) or { return fail(err.msg()) }
	vflags := parsed.values['vflags'] or { '' }
	res := minimize_crash(parsed.positionals[0], parsed.positionals[1], timeout_s, vflags) or {
		return fail(err.msg())
	}
	println('vfuzz: minimized ${res.original_size} -> ${res.minimized_size} bytes, written to `${res.output_path}`')
	return 0
}
