import os

$if !windows {
	#include <errno.h>
}

// The process id keeps two copies of this test, run at once, out of each other's folder.
const tfolder = os.join_path(os.vtmp_dir(), 'os_replace_file_tests_${os.getpid()}')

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
// A missing src is a not-found error against every dst, and dst is left as it was.
fn test_a_file_replaces_a_file_and_never_goes_into_a_folder() {
	noent := os.error_code_noent
	check([
		Cell{'file', 'missing', 0, src_file, 'missing'},
		Cell{'file', 'file', 0, src_file, 'missing'},
		Cell{'file', 'link_file', 0, src_file, 'missing'},
		Cell{'link', 'missing', 0, src_link, 'missing'},
		Cell{'link', 'file', 0, src_link, 'missing'},
		Cell{'link', 'link_file', 0, src_link, 'missing'},
		Cell{'dir', 'missing', 0, src_dir, 'missing'},
		Cell{'missing', 'missing', noent, 'missing', 'missing'},
		Cell{'missing', 'file', noent, dst_file, 'missing'},
		Cell{'missing', 'readonly', noent, dst_file, 'missing'},
		Cell{'missing', 'held', noent, dst_file, 'missing'},
		Cell{'missing', 'empty_dir', noent, 'dir[]', 'missing'},
		Cell{'missing', 'nonempty_dir', noent, dst_full, 'missing'},
		Cell{'missing', 'link_file', noent, 'link->file(dstlt)', 'missing'},
		Cell{'missing', 'link_dir', noent, 'link->dir(dstltd)', 'missing'},
	])
}

// A file or a link src over a folder at dst is an error, never a move into it, with dst and src
// as they were. A folder src over a folder is in the next test.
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

// These differences between the systems are pinned (others may exist): Windows refuses a
// read-only dst, a dst that is open (`held`: this process opens it with `os.open_file`) and a
// link to a folder, and lets a folder replace a file; POSIX rename(2) replaces the first three
// and lets a folder replace only an empty folder.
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
		// POSIX allows either code for a folder that is not empty. `-freestanding` and `-syscalls`
		// builds report the Linux numbers on every system: `ENOTEMPTY` 39 and `EEXIST` 17.
		mut want := [C.ENOTEMPTY, C.EEXIST]
		$if freestanding || syscalls {
			want = [39, 17]
		}
		code, after_dst, after_src := run_cell(Cell{'dir', 'nonempty_dir', 0, '', ''}) or {
			panic(err)
		}
		assert code in want, 'dir -> nonempty_dir: code ${code}'
		assert after_dst == dst_full && after_src == src_dir
	}
}

// Two hard links to one file: Windows removes `src`; POSIX rename(2) does nothing and succeeds.
fn test_hard_links_to_one_file() {
	base := os.join_path(tfolder, 'hardlink')
	os.mkdir_all(base)!
	src := os.join_path(base, 'src')
	dst := os.join_path(base, 'dst')
	os.write_file(src, 'SRC')!
	os.link(src, dst)!
	os.replace_file(src, dst) or { assert false, 'hard links: ${err.code()} ${err.msg()}' }
	assert describe(dst) == src_file
	$if windows {
		assert describe(src) == 'missing'
	} $else {
		assert describe(src) == src_file
	}
}

// A separator at the end of `dst`: Windows drops it, replacing a file at `dst` or creating a
// missing `dst`. POSIX refuses it: `ENOTDIR` over a file; over nothing, `ENOTDIR` on Linux and
// `ENOENT` on macOS (other systems were not tried, so either code passes there).
fn test_a_separator_at_the_end_of_dst() {
	for sep in ['/', os.path_separator] {
		for dst_exists in [true, false] {
			base := os.join_path(tfolder, 'trailing_${int(sep[0])}_${dst_exists}')
			os.mkdir_all(base)!
			src := os.join_path(base, 'src')
			dst := os.join_path(base, 'dst')
			os.write_file(src, 'SRC')!
			if dst_exists {
				os.write_file(dst, 'DST')!
			}
			mut code := 0
			os.replace_file(src, dst + sep) or {
				code = if err.code() == 0 { -1 } else { err.code() }
			}
			$if windows {
				assert code == 0, 'dst${sep} (exists: ${dst_exists}): code ${code}'
				assert describe(dst) == src_file && describe(src) == 'missing'
			} $else {
				mut want := [C.ENOTDIR]
				if !dst_exists {
					$if macos {
						want = [C.ENOENT]
					} $else $if !linux {
						want = [C.ENOTDIR, C.ENOENT]
					}
				}
				assert code in want, 'dst${sep} (exists: ${dst_exists}): code ${code}'
				assert describe(dst) == (if dst_exists { dst_file } else { 'missing' })
				assert describe(src) == src_file
			}
		}
	}
}

// On Windows a `\\?\` path is passed to the system as it is, so a `/` in it is not a separator
// there; replace_file turns every `/` into `\` first. Other systems have no such paths.
fn test_a_verbatim_windows_path_spelled_with_slashes() {
	$if windows {
		base := os.real_path(os.join_path(tfolder, 'verbatim'))
		os.mkdir_all(base)!
		os.write_file(os.join_path(base, 'src'), 'SRC')!
		os.write_file(os.join_path(base, 'dst'), 'DST')!
		prefix := '\\\\?\\' + base
		os.replace_file(prefix + '/src', prefix + '/dst') or {
			assert false, 'verbatim path: ${err.code()} ${err.msg()}'
		}
		assert describe(os.join_path(base, 'dst')) == src_file
		assert describe(os.join_path(base, 'src')) == 'missing'
	}
}

// other_volume_dir returns a folder on another volume than `tfolder`, or '' when none is found.
// It tries `VTEST_OTHER_VOLUME_DIR`, then `/dev/shm`, then `os.cache_dir()`.
fn other_volume_dir() string {
	for cand in [os.getenv('VTEST_OTHER_VOLUME_DIR'), '/dev/shm', os.cache_dir()] {
		if cand == '' || !os.is_dir(cand) {
			continue
		}
		$if windows {
			a := os.real_path(tfolder).to_lower()
			b := os.real_path(cand).to_lower()
			if a.len < 2 || b.len < 2 || a[..2] == b[..2] {
				continue
			}
		} $else {
			sa := os.stat(tfolder) or { continue }
			sb := os.stat(cand) or { continue }
			if sa.dev == sb.dev {
				continue
			}
		}
		dir := os.join_path(cand, 'os_replace_file_xvol_${os.getpid()}')
		os.mkdir_all(dir) or { continue }
		return dir
	}
	return ''
}

// It never copies: across volumes it fails with `EXDEV`, or on Windows with
// `ERROR_NOT_SAME_DEVICE` (17), which `os.is_exist` takes for `EEXIST`; both files stay as
// they were.
fn test_it_never_copies_to_another_volume() {
	other := other_volume_dir()
	if other == '' {
		eprintln('skipped the cross-volume case: no folder on another volume (set VTEST_OTHER_VOLUME_DIR)')
		return
	}
	defer {
		os.rmdir_all(other) or {}
	}
	src := os.join_path(tfolder, 'xvol_src')
	dst := os.join_path(other, 'xvol_dst')
	os.write_file(src, 'SRC')!
	os.write_file(dst, 'DST')!
	os.replace_file(src, dst) or {
		$if windows {
			assert err.code() == 17, 'cross-volume: code ${err.code()}'
			assert os.is_exist(err)
		} $else $if freestanding || syscalls {
			assert err.code() == 18, 'cross-volume: code ${err.code()}'
		} $else {
			assert err.code() == C.EXDEV, 'cross-volume: code ${err.code()}'
		}
		assert describe(src) == src_file && describe(dst) == dst_file
		return
	}
	assert false, 'replace_file copied ${src} to another volume (${dst})'
}

// os declares `MoveFileExW` under a private V name, so a program that declares
// `C.MoveFileExW` itself, with another signature, still compiles beside it.
fn test_a_program_may_declare_movefileexw_itself() {
	$if windows {
		base := os.join_path(tfolder, 'own_decl')
		os.mkdir_all(base)!
		source := os.join_path(base, 'own_decl.v')
		exe := os.join_path(base, 'own_decl.exe')
		os.write_file(source, [
			'import os',
			'',
			'#include <windows.h>',
			'',
			'fn C.MoveFileExW(existing &u16, new_name &u16, flags u32) bool',
			'',
			'fn main() {',
			"\tmoved := C.MoveFileExW('own_decl_missing_a'.to_wide(), 'own_decl_missing_b'.to_wide(), 1)",
			'\tprintln(\'moved=\${moved} exists=\${os.exists("own_decl_missing_b")}\')',
			'}',
		].join('\n'))!
		built := os.exec([@VEXE, '-o', exe, source])
		assert built.exit_code == 0, built.output
		ran := os.exec([exe])
		assert ran.exit_code == 0, ran.output
		assert ran.output.trim_space() == 'moved=false exists=false', ran.output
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
		assert err.msg().ends_with(': ' + os.get_error_msg(err.code())), err.msg()
		return
	}
	assert false, 'replace_file over a folder succeeded'
}

// In `-syscalls` builds `os.rename` takes its reason from the same errno table.
fn test_a_syscalls_rename_error_names_the_reason() {
	$if syscalls {
		missing := os.join_path(tfolder, 'rename_message', 'missing')
		os.rename(missing, missing + '_dst') or {
			assert err.msg().ends_with(': ' + os.get_error_msg(err.code())), err.msg()
			return
		}
		assert false, 'renaming a missing file succeeded'
	}
}
