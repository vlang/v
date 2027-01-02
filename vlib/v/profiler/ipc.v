// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module profiler

import os
import time

// Per-user private directory for profiler IPC. Using a user-specific component
// keeps the snapshot out of the shared part of the system temp directory.
pub const profiler_data_dir = os.join_path(os.temp_dir(), 'v_profiler_${profiler_user_tag()}')

// Default path for profiler data exchange
pub const profiler_data_path = os.join_path(profiler_data_dir, 'v_profiler.dat')

const max_profiler_snapshot_size = 16 * 1024 * 1024

// profiler_user_tag returns a filesystem-safe, stable per-user directory tag.
fn profiler_user_tag() string {
	$if windows {
		home := os.user_home_dir() or { os.temp_dir() }
		mut hash := u64(14695981039346656037)
		for b in home.bytes() {
			hash ^= u64(b)
			hash *= 1099511628211
		}
		return 'u${u32(hash)}'
	} $else {
		return 'u${os.getuid()}'
	}
}

// profiler_snapshot_stat_is_safe reports whether st describes a regular file
// with no group/world access owned by the current user (on POSIX).
fn profiler_snapshot_stat_is_safe(st os.Stat) bool {
	if st.get_filetype() != .regular || st.size > max_profiler_snapshot_size {
		return false
	}
	$if windows {
	} $else {
		if int(st.uid) != os.getuid() || st.mode & 0o077 != 0 {
			return false
		}
	}
	return true
}

// profiler_private_dir_is_safe reports whether path is a private 0700 directory
// owned by the current user and is not a symlink.
fn profiler_private_dir_is_safe(path string) bool {
	if os.is_link(path) {
		return false
	}
	st := os.lstat(path) or { return false }
	if st.get_filetype() != .directory {
		return false
	}
	$if windows {
	} $else {
		if int(st.uid) != os.getuid() || st.mode & 0o077 != 0 {
			return false
		}
	}
	return true
}

// Snapshot represents a point-in-time view of profiler state for IPC
pub struct Snapshot {
pub mut:
	timestamp    i64
	frame_count  u64
	live_bytes   u64
	peak_bytes   u64
	total_allocs u64
	total_frees  u64
	frames       []FrameData
	allocs       []AllocRecord
}

// write_snapshot writes the current profiler state to the shared file
// Call this at the end of each frame in the profiled application
pub fn write_snapshot() {
	write_snapshot_to(profiler_data_path)
}

// write_snapshot_to writes profiler state to a specific path
pub fn write_snapshot_to(path string) {
	if profiler_state.mu == unsafe { nil } {
		return
	}

	profiler_state.mu.lock()
	defer {
		profiler_state.mu.unlock()
	}

	// Build snapshot data as simple text format (easy to parse)
	mut sb := []u8{cap: 4096}

	// Header with stats
	sb << 'V3PROF1\n'.bytes() // Version marker
	sb << 'T:${time.sys_mono_now()}\n'.bytes()
	sb << 'F:${profiler_state.current_frame}\n'.bytes()
	sb << 'L:${profiler_state.live_bytes}\n'.bytes()
	sb << 'P:${profiler_state.peak_bytes}\n'.bytes()
	sb << 'A:${profiler_state.total_allocs}\n'.bytes()
	sb << 'R:${profiler_state.total_frees}\n'.bytes()

	// Frame data (last 200 frames max)
	start_frame := if profiler_state.frames.len > 200 {
		profiler_state.frames.len - 200
	} else {
		0
	}
	sb << 'FRAMES:${profiler_state.frames.len - start_frame}\n'.bytes()
	for i := start_frame; i < profiler_state.frames.len; i++ {
		frame := profiler_state.frames[i]
		sb << '${frame.frame_num},${frame.new_bytes},${frame.freed_bytes},${frame.live_bytes}\n'.bytes()
	}

	// Allocation records (last 1000 max, for performance)
	start_alloc := if profiler_state.allocs.len > 1000 {
		profiler_state.allocs.len - 1000
	} else {
		0
	}
	sb << 'ALLOCS:${profiler_state.allocs.len - start_alloc}\n'.bytes()
	for i := start_alloc; i < profiler_state.allocs.len; i++ {
		alloc := profiler_state.allocs[i]
		freed_val := if alloc.freed { '1' } else { '0' }
		// The file path is emitted last and its line-breaking characters are
		// stripped, so a path containing commas cannot be mistaken for extra
		// fields by the comma-splitting reader.
		safe_file := alloc.file.replace('\n', ' ').replace('\r', ' ')
		// ptr,size,frame,freed,free_frame,line,file
		sb << '${u64(alloc.ptr)},${alloc.size},${alloc.frame},${freed_val},${alloc.free_frame},${alloc.line},${safe_file}\n'.bytes()
	}

	sb << 'END\n'.bytes()

	mut parent := os.dir(path)
	if parent == '' {
		parent = '.'
	}
	if parent == profiler_data_dir && !profiler_private_dir_is_safe(parent) {
		os.mkdir_all(parent, mode: 0o700) or { return }
		if !profiler_private_dir_is_safe(parent) {
			return
		}
	}

	// Write atomically through a uniquely named, exclusively created 0600 file:
	// O_EXCL refuses an existing file or symlink at the temp path, and the
	// random suffix prevents temp-file squishing.
	tmp_path, mut file := os.create_temp_file(parent) or { return }
	file.write(sb) or {
		file.close()
		os.rm(tmp_path) or {}
		return
	}
	file.close()

	// Never replace a symlink, a directory, or a file belonging to another user.
	if os.exists(path) {
		mut safe := false
		if st := os.lstat(path) {
			safe = !os.is_link(path) && profiler_snapshot_stat_is_safe(st)
		}
		if !safe {
			os.rm(tmp_path) or {}
			return
		}
	}
	os.rename(tmp_path, path) or {
		os.rm(tmp_path) or {}
		return
	}
}

// read_snapshot reads profiler state from the shared file
// Returns none if file doesn't exist or is invalid
pub fn read_snapshot() ?Snapshot {
	return read_snapshot_from(profiler_data_path)
}

// read_snapshot_from reads profiler state from a specific path
pub fn read_snapshot_from(path string) ?Snapshot {
	if os.is_link(path) {
		return none
	}
	st := os.lstat(path) or { return none }
	if !profiler_snapshot_stat_is_safe(st) {
		return none
	}
	mut file := os.open_file_opts(path, os.OpenOptions{ mode: 'r', no_follow: true }) or {
		return none
	}
	defer {
		file.close()
	}
	content := file.read_bytes(int(st.size)).bytestr()
	lines := content.split_into_lines()

	if lines.len < 7 || lines[0] != 'V3PROF1' {
		return none
	}

	mut snap := Snapshot{}

	// Parse header
	snap.timestamp = parse_value(lines[1], 'T:')
	snap.frame_count = u64(parse_value(lines[2], 'F:'))
	snap.live_bytes = u64(parse_value(lines[3], 'L:'))
	snap.peak_bytes = u64(parse_value(lines[4], 'P:'))
	snap.total_allocs = u64(parse_value(lines[5], 'A:'))
	snap.total_frees = u64(parse_value(lines[6], 'R:'))

	mut line_idx := 7

	// Parse frames
	if line_idx < lines.len && lines[line_idx].starts_with('FRAMES:') {
		num_frames := lines[line_idx].all_after('FRAMES:').int()
		line_idx++
		for _ in 0 .. num_frames {
			if line_idx >= lines.len {
				break
			}
			parts := lines[line_idx].split(',')
			if parts.len >= 4 {
				snap.frames << FrameData{
					frame_num:   u64(parts[0].i64())
					new_bytes:   u64(parts[1].i64())
					freed_bytes: u64(parts[2].i64())
					live_bytes:  u64(parts[3].i64())
				}
			}
			line_idx++
		}
	}

	// Parse allocs
	if line_idx < lines.len && lines[line_idx].starts_with('ALLOCS:') {
		num_allocs := lines[line_idx].all_after('ALLOCS:').int()
		line_idx++
		for _ in 0 .. num_allocs {
			if line_idx >= lines.len {
				break
			}
			parts := lines[line_idx].split(',')
			if parts.len >= 7 {
				// ptr,size,frame,freed,free_frame,line,file — the file is last
				// and may itself contain commas, so rejoin the trailing fields.
				snap.allocs << AllocRecord{
					ptr:        unsafe { voidptr(u64(parts[0].i64())) }
					size:       parts[1].int()
					frame:      u64(parts[2].i64())
					freed:      parts[3] == '1'
					free_frame: u64(parts[4].i64())
					line:       parts[5].int()
					file:       parts[6..].join(',')
				}
			}
			line_idx++
		}
	}

	return snap
}

fn parse_value(line string, prefix string) i64 {
	if line.starts_with(prefix) {
		return line.all_after(prefix).i64()
	}
	return 0
}

// frame_end_with_snapshot ends the frame and writes a snapshot
// Use this instead of frame_end() when you want live monitoring
pub fn frame_end_with_snapshot() {
	frame_end()
	write_snapshot()
}
