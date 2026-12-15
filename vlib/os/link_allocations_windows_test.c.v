// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.symlink` and `os.link` convert both paths to UTF-16 buffers for
// `CreateSymbolicLinkW` and `CreateHardLinkW`. Without a collector a buffer that is not freed
// stays allocated, so the test counts the live blocks of the size each buffer has,
// `(len + 1) * 2` bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII path `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

type LinkFn = fn (string, string) !

// live_after_links counts the live blocks of `size` bytes that start with `text` after `calls`
// links to `origin` named `<folder>\<prefix>NNN`, then after `calls` attempts on the same names,
// which exist by then. It returns the two counts and the error codes of the second round.
fn live_after_links(link_fn LinkFn, origin string, folder string, prefix string, text string, size u64) ([]int, []int) {
	C.rename_heap_watch_text(&char(text.str), size)
	for index in 0 .. calls {
		link_fn(origin, os.join_path(folder, '${prefix}${index:03}')) or { panic(err) }
	}
	created := C.rename_heap_live_count()
	C.rename_heap_watch_text(&char(text.str), size)
	mut codes := []int{}
	for index in 0 .. calls {
		link_fn(origin, os.join_path(folder, '${prefix}${index:03}')) or {
			codes << err.code()
			continue
		}
		panic('a link over an existing path succeeded')
	}
	return [created, C.rename_heap_live_count()], codes
}

// check_links makes each kind of link twice in a fresh folder: once counting the buffer of the new
// path, once that of the origin. The second round of each fails, because the paths exist
// (ERROR_ALREADY_EXISTS).
fn check_links(link_fn LinkFn, name string) ! {
	folder := os.join_path(os.vtmp_dir(), '${name}_allocations_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	origin := os.join_path(folder, 'an_origin_file_with_a_long_name')
	os.write_file(origin, 'FILE CONTENT')!
	first := os.join_path(folder, 'link_000')
	assert wide_size(first) != wide_size(origin)
	// The count sees a buffer: one `to_wide` of a path that long is one live block until freed.
	C.rename_heap_watch_text(&char(first.str), wide_size(first))
	probe := first.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	target_live, codes := live_after_links(link_fn, origin, folder, 'link_', os.join_path(folder, 'link_'),
		wide_size(first))
	for index in 0 .. calls {
		os.rm(os.join_path(folder, 'link_${index:03}'))!
	}
	origin_live, _ := live_after_links(link_fn, origin, folder, 'link_', origin, wide_size(origin))
	assert codes == []int{len: calls, init: 183}
	assert [target_live, origin_live] == [[0, 0], [0, 0]], '${name}: live buffers after: the new path, the origin'
}

fn test_symlink_frees_the_buffers_of_both_paths() ! {
	// Older Windows versions, and accounts without symlink privileges or Developer Mode, cannot
	// make symlinks at all (ERROR_PRIVILEGE_NOT_HELD, or ERROR_INVALID_PARAMETER for the
	// unprivileged flag), as in link_errors_windows_test.v.
	folder := os.join_path(os.vtmp_dir(), 'symlink_probe_${os.getpid()}')
	os.mkdir_all(folder)!
	defer { os.rmdir_all(folder) or {} }
	origin := os.join_path(folder, 'origin')
	os.write_file(origin, 'FILE CONTENT')!
	os.symlink(origin, os.join_path(folder, 'link')) or {
		if err.code() == 1314 || err.code() == 87 {
			eprintln('skipping the symlink allocation test: ${err}')
			return
		}
		return err
	}
	check_links(os.symlink, 'symlink')!
}

fn test_link_frees_the_buffers_of_both_paths() ! {
	check_links(os.link, 'link')!
}
