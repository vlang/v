import os

$if !windows {
	#include <errno.h>
}

const tfolder = os.join_path(os.vtmp_dir(), 'os_replace_file_tests')

fn testsuite_begin() {
	os.rmdir_all(tfolder) or {}
	os.mkdir_all(tfolder)!
}

fn testsuite_end() {
	os.rmdir_all(tfolder) or {}
}

// describe tells what is at `p`. Every object says where it came from: a source file holds
// `SRC`, a source folder holds `from_src.txt`, a destination file holds `DST`, a destination
// folder holds `inner.txt`, and a link names its target (`srclt`, `dstlt`, `dstltd`). Outside
// Windows the target is read with `os.readlink`, as `os.real_path` does not follow a link in a
// `-syscalls` build; on Windows `os.readlink` fails for these links, and `os.real_path` is used.
fn describe(p string) string {
	if os.is_link(p) {
		kind := if os.is_dir(p) { 'dir' } else { 'file' }
		target := $if windows { os.real_path(p) } $else { os.readlink(p) or { '?' } }
		return 'link->${kind}(${os.file_name(target)})'
	}
	if os.is_dir(p) {
		mut names := os.ls(p) or { []string{} }
		names.sort()
		return 'dir${names}'
	}
	if os.exists(p) {
		return 'file:' + (os.read_file(p) or { '?' })
	}
	return 'missing'
}

struct Cell {
	src       string // file, dir, link or missing
	dst       string // missing, file, readonly, empty_dir, nonempty_dir, link_file, link_dir or held
	code      int    // 0 when replace_file succeeds
	after_dst string
	after_src string
}

// run_cell makes src and dst in a fresh folder, calls os.replace_file and returns the error
// code (0 for success) and what is at dst and at src afterwards. A link that cannot be made
// (Windows without the right to create symbolic links) returns `skip`.
fn run_cell(c Cell) !(int, string, string) {
	base := os.join_path(tfolder, '${c.src}_${c.dst}')
	os.rmdir_all(base) or {}
	os.mkdir_all(base)!
	src := os.join_path(base, 'src')
	dst := os.join_path(base, 'dst')
	match c.src {
		'file' {
			os.write_file(src, 'SRC')!
		}
		'dir' {
			os.mkdir(src)!
			os.write_file(os.join_path(src, 'from_src.txt'), 'SRCDIR')!
		}
		'link' {
			os.write_file(os.join_path(base, 'srclt'), 'LT-SRC')!
			os.symlink(os.join_path(base, 'srclt'), src) or { return error('skip') }
		}
		else {}
	}
	match c.dst {
		'file', 'held', 'readonly' {
			os.write_file(dst, 'DST')!
		}
		'empty_dir' {
			os.mkdir(dst)!
		}
		'nonempty_dir' {
			os.mkdir(dst)!
			os.write_file(os.join_path(dst, 'inner.txt'), 'INNER')!
		}
		'link_file' {
			os.write_file(os.join_path(base, 'dstlt'), 'LT-DST')!
			os.symlink(os.join_path(base, 'dstlt'), dst) or { return error('skip') }
		}
		'link_dir' {
			os.mkdir(os.join_path(base, 'dstltd'))!
			os.write_file(os.join_path(base, 'dstltd', 'inner.txt'), 'INNER')!
			os.symlink(os.join_path(base, 'dstltd'), dst) or { return error('skip') }
		}
		else {}
	}
	if c.dst == 'readonly' {
		os.chmod(dst, 0o444)!
	}
	mut held := os.File{}
	if c.dst == 'held' {
		held = os.open_file(dst, 'r')!
	}
	mut code := 0
	os.replace_file(src, dst) or {
		// An error must carry the system's code; one with code 0 must not read as success.
		code = if err.code() == 0 { -1 } else { err.code() }
	}
	if c.dst == 'held' {
		held.close()
	}
	after_dst, after_src := describe(dst), describe(src)
	if c.dst == 'readonly' && os.exists(dst) {
		os.chmod(dst, 0o666) or {}
	}
	return code, after_dst, after_src
}

fn check(cells []Cell) {
	for c in cells {
		code, after_dst, after_src := run_cell(c) or {
			assert err.msg() == 'skip', '${c.src} -> ${c.dst}: ${err}'
			eprintln('skipped ${c.src} -> ${c.dst}: no symbolic links here')
			continue
		}
		assert code == c.code, '${c.src} -> ${c.dst}: code ${code}, want ${c.code}'
		assert after_dst == c.after_dst, '${c.src} -> ${c.dst}: dst is ${after_dst}'
		assert after_src == c.after_src, '${c.src} -> ${c.dst}: src is ${after_src}'
	}
}

const src_file = 'file:SRC'
const src_dir = "dir['from_src.txt']"
const src_link = 'link->file(srclt)'
const dst_file = 'file:DST'
const dst_full = "dir['inner.txt']"

// The cases every platform agrees on: a file replaces a file or a link to a file (the link
// itself, never its target), is moved to a free name, and is never moved into a folder at dst.
// A missing src is a not-found error and changes nothing.
fn test_a_file_replaces_a_file_and_never_goes_into_a_folder() {
	check([
		Cell{'file', 'missing', 0, src_file, 'missing'},
		Cell{'file', 'file', 0, src_file, 'missing'},
		Cell{'file', 'link_file', 0, src_file, 'missing'},
		Cell{'link', 'missing', 0, src_link, 'missing'},
		Cell{'link', 'file', 0, src_link, 'missing'},
		Cell{'link', 'link_file', 0, src_link, 'missing'},
		Cell{'dir', 'missing', 0, src_dir, 'missing'},
	])
	for d in ['missing', 'file', 'readonly', 'empty_dir', 'nonempty_dir', 'link_file', 'link_dir',
		'held'] {
		base := os.join_path(tfolder, 'missing_${d}')
		os.rmdir_all(base) or {}
		os.mkdir_all(base) or { panic(err) }
		os.replace_file(os.join_path(base, 'src'), os.join_path(base, 'dst')) or {
			assert os.is_not_exist(err), 'missing -> ${d}: ${err.code()} ${err.msg()}'
			continue
		}
		assert false, 'missing -> ${d}: replace_file succeeded'
	}
}

// A folder at dst is an error, never a move into it, with dst and src as they were.
fn test_a_folder_at_dst_is_an_error_and_nothing_moves() {
	$if windows {
		denied := os.error_code_denied
		check([
			Cell{'file', 'empty_dir', denied, 'dir[]', src_file},
			Cell{'file', 'nonempty_dir', denied, dst_full, src_file},
			Cell{'link', 'nonempty_dir', denied, dst_full, src_link},
		])
	} $else {
		check([
			Cell{'file', 'empty_dir', C.EISDIR, 'dir[]', src_file},
			Cell{'file', 'nonempty_dir', C.EISDIR, dst_full, src_file},
			Cell{'link', 'nonempty_dir', C.EISDIR, dst_full, src_link},
		])
	}
}

// Where the systems differ, each is pinned: Windows refuses a read-only dst, a dst another
// process has open and a link to a folder, and lets a folder replace a file; POSIX rename(2)
// replaces the first three and lets a folder replace only an empty folder.
fn test_the_platform_differences_are_as_documented() {
	$if windows {
		denied := os.error_code_denied
		check([
			Cell{'file', 'readonly', denied, dst_file, src_file},
			Cell{'file', 'held', denied, dst_file, src_file},
			Cell{'file', 'link_dir', denied, 'link->dir(dstltd)', src_file},
			Cell{'dir', 'file', 0, src_dir, 'missing'},
			Cell{'dir', 'empty_dir', denied, 'dir[]', src_dir},
			Cell{'dir', 'nonempty_dir', denied, dst_full, src_dir},
			Cell{'link', 'readonly', denied, dst_file, src_link},
			Cell{'link', 'held', denied, dst_file, src_link},
			Cell{'link', 'empty_dir', denied, 'dir[]', src_link},
			Cell{'link', 'link_dir', denied, 'link->dir(dstltd)', src_link},
			Cell{'dir', 'readonly', denied, dst_file, src_dir},
			Cell{'dir', 'held', denied, dst_file, src_dir},
			Cell{'dir', 'link_file', 0, src_dir, 'missing'},
			Cell{'dir', 'link_dir', denied, 'link->dir(dstltd)', src_dir},
		])
	} $else {
		check([
			Cell{'file', 'readonly', 0, src_file, 'missing'},
			Cell{'file', 'held', 0, src_file, 'missing'},
			Cell{'file', 'link_dir', 0, src_file, 'missing'},
			Cell{'dir', 'file', C.ENOTDIR, dst_file, src_dir},
			Cell{'dir', 'empty_dir', 0, src_dir, 'missing'},
			Cell{'link', 'readonly', 0, src_link, 'missing'},
			Cell{'link', 'held', 0, src_link, 'missing'},
			Cell{'link', 'empty_dir', C.EISDIR, 'dir[]', src_link},
			Cell{'link', 'link_dir', 0, src_link, 'missing'},
			Cell{'dir', 'readonly', C.ENOTDIR, dst_file, src_dir},
			Cell{'dir', 'held', C.ENOTDIR, dst_file, src_dir},
			Cell{'dir', 'link_file', C.ENOTDIR, 'link->file(dstlt)', src_dir},
			Cell{'dir', 'link_dir', C.ENOTDIR, 'link->dir(dstltd)', src_dir},
		])
		// POSIX allows either code for a folder that is not empty.
		code, after_dst, after_src := run_cell(Cell{'dir', 'nonempty_dir', 0, '', ''}) or {
			panic(err)
		}
		assert code in [C.ENOTEMPTY, C.EEXIST], 'dir -> nonempty_dir: code ${code}'
		assert after_dst == dst_full && after_src == src_dir
	}
}

// The error names both paths and the reason, and carries the system's code.
fn test_the_error_names_both_paths() {
	base := os.join_path(tfolder, 'message')
	os.mkdir_all(os.join_path(base, 'dst'))!
	src := os.join_path(base, 'src')
	os.write_file(src, 'SRC')!
	dst := os.join_path(base, 'dst')
	os.replace_file(src, dst) or {
		assert err.msg().contains(src) && err.msg().contains(dst), err.msg()
		assert err.code() != 0
		return
	}
	assert false, 'replace_file over a folder succeeded'
}
