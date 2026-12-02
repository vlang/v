module modulecache

import os
import time

#flag @VMODROOT/vlib/v/modulecache/file_metadata.o

fn C.v3_modulecache_file_metadata(&char, &u64, &u64, &u64, &u64, &u64, &u64, &u64) int

// coarse_mtime_recent_seconds bounds how long a whole-second modification time
// counts as too recent to identify the file. FAT and exFAT keep modification
// times in 2 second steps and HFS+ in 1 second steps.
const coarse_mtime_recent_seconds = 3

// settled_seconds is how long ago a file must have changed for its metadata to show any later
// change: file systems keep times in steps of up to 2 seconds.
const settled_seconds = 3

// FileMetadata is what identifies the state of a file.
struct FileMetadata {
	device            u64
	inode             u64
	size              u64
	mtime_seconds     u64
	mtime_nanoseconds u64
	ctime_seconds     u64
	ctime_nanoseconds u64
}

fn (m &FileMetadata) signature() string {
	return '${@VCURRENTHASH}:${m.device}:${m.inode}:${m.size}:${m.mtime_seconds}:${m.mtime_nanoseconds}:${m.ctime_seconds}:${m.ctime_nanoseconds}'
}

fn read_file_metadata(path string) ?FileMetadata {
	mut device := u64(0)
	mut inode := u64(0)
	mut size := u64(0)
	mut mtime_seconds := u64(0)
	mut mtime_nanoseconds := u64(0)
	mut ctime_seconds := u64(0)
	mut ctime_nanoseconds := u64(0)
	result := C.v3_modulecache_file_metadata(&char(path.str), &device, &inode, &size,
		&mtime_seconds, &mtime_nanoseconds, &ctime_seconds, &ctime_nanoseconds)
	if result == 0 {
		return none
	}
	return FileMetadata{
		device:            device
		inode:             inode
		size:              size
		mtime_seconds:     mtime_seconds
		mtime_nanoseconds: mtime_nanoseconds
		ctime_seconds:     ctime_seconds
		ctime_nanoseconds: ctime_nanoseconds
	}
}

// settled_file_metadata returns the metadata of the file at `path` if every change that is made
// to it from now on gives it other metadata: it last changed a while ago, so the time of a new
// change (which no program can set) is a later one. Otherwise, and where there is no metadata to
// rely on, it returns an empty string; only the contents tell then whether the file changed.
pub fn settled_file_metadata(path string) string {
	if file_metadata_disabled_for(path) {
		return ''
	}
	metadata := read_file_metadata(path) or { return '' }
	latest := i64(time.utc().unix()) - settled_seconds
	if i64(metadata.mtime_seconds) > latest || i64(metadata.ctime_seconds) > latest {
		return ''
	}
	return metadata.signature()
}

// file_unchanged_since reports whether the file at `path` is known to be what it was at the time
// `unix_seconds`, and before: it last changed so long before that time that no change after it
// can have the same time. Without metadata to rely on, it is not known.
pub fn file_unchanged_since(path string, unix_seconds i64) bool {
	if file_metadata_disabled_for(path) {
		return false
	}
	metadata := read_file_metadata(path) or { return false }
	latest := unix_seconds - settled_seconds
	return i64(metadata.mtime_seconds) <= latest && i64(metadata.ctime_seconds) <= latest
}

// file_metadata_signature returns a precise identity for an unchanged cache input.
// Include the running compiler build so a memoized source signature cannot survive
// a compiler update and make a new checker replay stale cached diagnostics.
// An empty result means the metadata cannot identify the file: the file system
// reports no identity for it (some network redirectors on Windows) or no change
// time (FAT and exFAT on Windows), or it was modified so recently that another
// same-size edit could still leave identical metadata. Callers must then compare
// the file contents instead, see file_change_signature.
pub fn file_metadata_signature(path string) string {
	if file_metadata_disabled_for(path) {
		return ''
	}
	metadata := read_file_metadata(path) or { return '' }
	if coarse_mtime_is_recent(metadata.mtime_seconds, metadata.mtime_nanoseconds, time.utc().unix()) {
		return ''
	}
	return metadata.signature()
}

// coarse_mtime_is_recent reports whether a modification time without a
// sub-second part is too recent, or in the future, for the metadata to tell a
// later same-size edit apart: on a file system with coarse timestamps such an
// edit can land in the same timestamp step. Once the step is over, any edit gets
// a strictly later timestamp.
fn coarse_mtime_is_recent(mtime_seconds u64, mtime_nanoseconds u64, now_seconds i64) bool {
	if mtime_nanoseconds != 0 {
		return false
	}
	return i64(mtime_seconds) > now_seconds - coarse_mtime_recent_seconds
}

// file_metadata_disabled_for lets tests simulate a file system without file
// identities for the paths listed in V3_TEST_NO_FILE_METADATA.
fn file_metadata_disabled_for(path string) bool {
	listed := os.getenv('V3_TEST_NO_FILE_METADATA')
	if listed == '' {
		return false
	}
	resolved := os.real_path(path)
	for entry in listed.split(os.path_delimiter) {
		if entry != '' && os.real_path(entry) == resolved {
			return true
		}
	}
	return false
}
