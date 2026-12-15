module modulecache

import os
import time

#flag @VMODROOT/vlib/v/modulecache/file_metadata.o

fn C.v3_modulecache_file_metadata(&char, int, &u64, &u64, &u64, &u64, &u64, &u64, &u64) int

// coarse_mtime_recent_seconds bounds how long a whole-second modification time
// counts as too recent to identify the file. FAT and exFAT keep modification
// times in 2 second steps and HFS+ in 1 second steps.
const coarse_mtime_recent_seconds = 3

// settled_seconds is how long a file must have been stable for a later change
// to fall outside the original timestamp's resolution.
const settled_seconds = 3

// settled_file_metadata returns a file identity after its timestamps have settled.
pub fn settled_file_metadata(path string) string {
	metadata := file_metadata_of(path) or { return '' }
	latest := time.utc().unix() - settled_seconds
	if i64(metadata.mtime_seconds) > latest || i64(metadata.ctime_seconds) > latest {
		return ''
	}
	return metadata.signature()
}

// file_unchanged_since reports if metadata establishes that the file predates unix_seconds.
pub fn file_unchanged_since(path string, unix_seconds i64) bool {
	metadata := file_metadata_of(path) or { return false }
	latest := unix_seconds - settled_seconds
	return i64(metadata.mtime_seconds) <= latest && i64(metadata.ctime_seconds) <= latest
}

// path_identities returns the device and inode of `path` and of every directory above it, keyed
// by path. paths_unchanged_since uses them to recognise a directory that is still the same one.
// Symbolic links are left out.
pub fn path_identities(path string) map[string]string {
	mut identities := map[string]string{}
	mut at := full_native_path(path)
	for _ in 0 .. 64 {
		if identity := native_identity(at) {
			identities[at] = identity
		}
		parent := native_parent(at)
		if parent == at {
			break
		}
		at = parent
	}
	return identities
}

// paths_unchanged_since reports whether metadata establishes that nothing on the path to any of
// `paths` changed since `unix_seconds`: neither the file, nor a directory or symbolic link that
// leads to it. When a directory is renamed into the place of another, or a link is pointed
// elsewhere, the file that is then at the path keeps its old times. The link, and the directory
// that holds the renamed entry, do not.
// `known` is the result of path_identities from that time. Directories above a source often
// change for unrelated reasons: a C compiler writes its temporary files to /tmp while it
// compiles a source below /tmp. So a directory that changed is still accepted if it is in
// `known` with the same identity and the next component of the path is too: an unchanged
// directory whose next entry is also unchanged still leads to the same place.
pub fn paths_unchanged_since(paths []string, unix_seconds i64, known map[string]string) bool {
	cutoff := (unix_seconds - settled_seconds) * 1_000_000_000
	mut same := map[string]bool{}
	for path, identity in known {
		if now := native_identity(path) {
			if now == identity {
				same[path] = true
			}
		}
	}
	mut checked := map[string]bool{}
	for path in paths {
		if !native_path_unchanged(full_native_path(path), '', cutoff, 0, same, mut checked) {
			return false
		}
	}
	return true
}

// full_native_path returns `path` from the root. It is not os.abs_path, which takes `..` out of
// the text, and so skips a link before it.
fn full_native_path(path string) string {
	return if os.is_abs_path(path) { path } else { os.join_path_single(os.getwd(), path) }
}

fn native_identity(path string) ?string {
	m := file_metadata_at(path, true)?
	if m.is_link {
		return none
	}
	return '${m.device}:${m.inode}'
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
	m := file_metadata_of(path) or { return '' }
	if coarse_mtime_is_recent(m.mtime_seconds, m.mtime_nanoseconds, time.utc().unix()) {
		return ''
	}
	return m.signature()
}

fn (m FileMetadata) signature() string {
	return '${@VCURRENTHASH}:${m.device}:${m.inode}:${m.size}:${m.mtime_seconds}:${m.mtime_nanoseconds}:${m.ctime_seconds}:${m.ctime_nanoseconds}'
}

// native_file_signatures_since identifies dependencies reported after a compile.
// The compiler may have opened an earlier target at any step of a path lookup.
// Check the change time of the directory entries and symlinks as well as the
// resolved file, then let the caller carry these identities through publication.
pub fn native_file_signatures_since(paths []string, started time.Time) ?map[string]string {
	mut signatures := map[string]string{}
	cutoff := started.unix_nano()
	for path in paths {
		m := file_metadata_of(path) or { return none }
		if m.changed_since(cutoff)
			|| coarse_mtime_is_recent(m.mtime_seconds, m.mtime_nanoseconds, started.unix()) {
			return none
		}
		signatures[path] = m.signature()
	}
	// Capture all the file identities first. If a directory was changed before
	// one of those reads, its later validation must see the change.
	mut checked := map[string]bool{}
	for path in paths {
		if !native_path_unchanged(path, '', cutoff, 0, map[string]bool{}, mut checked) {
			return none
		}
	}
	return signatures
}

fn (m FileMetadata) changed_since(cutoff i64) bool {
	// With whole-second metadata, a change in the same tick is ambiguous.
	precision := if m.ctime_nanoseconds == 0 { i64(999_999_999) } else { i64(0) }
	return i64(m.ctime_seconds) * 1_000_000_000 + i64(m.ctime_nanoseconds) + precision >= cutoff
}

// native_parent returns the directory containing path, or path itself for a root.
fn native_parent(path string) string {
	parent := os.dir(path)
	$if windows {
		// C: is a drive's working directory, whereas C:\\ is its root.
		if parent.len == 2 && parent[1] == `:` {
			return parent + os.path_separator
		}
	}
	return parent
}

// native_path_unchanged reports whether nothing on the path to `path` changed since `cutoff`.
// `toward` is the next component of the path below `path`, or '' at its end. `same` holds the
// paths whose recorded identity is unchanged.
fn native_path_unchanged(path string, toward string, cutoff i64, depth int, same map[string]bool, mut checked map[string]bool) bool {
	if path in checked {
		return true
	}
	if depth >= 40 {
		return false
	}
	parent := native_parent(path)
	if parent != path && !native_path_unchanged(parent, path, cutoff, depth, same, mut checked) {
		return false
	}
	if path in same && toward in same {
		return true
	}
	m := file_metadata_at(path, true) or { return false }
	if m.changed_since(cutoff) {
		return false
	}
	if m.is_link {
		link := os.readlink(path) or { return false }
		target := if os.is_abs_path(link) { link } else { '${parent}${os.path_separator}${link}' }
		if !native_path_unchanged(target, '', cutoff, depth + 1, same, mut checked) {
			return false
		}
	}
	checked[path] = true
	return true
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
