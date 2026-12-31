// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module os

import strings

// Eof error means that we reach the end of the file.
pub struct Eof {
	Error
}

pub const max_path_len = 4096

pub const wd_at_startup = getwd()

const f_ok = 0

const x_ok = 1

const w_ok = 2

const r_ok = 4

const read_lines_chunk_size = 128 * 1024

pub struct Result {
pub:
	exit_code int
	output    string
	// stderr string // TODO
}

@[unsafe]
pub fn (mut result Result) free() {
	unsafe { result.output.free() }
}

// executable_fallback is used when there is not a more platform specific and accurate implementation.
// It relies on path manipulation of os.args[0] and os.wd_at_startup, so it may not work properly in
// all cases, but it should be better, than just using os.args[0] directly.
fn executable_fallback() string {
	if args.len == 0 {
		// we are early in the bootstrap, os.args has not been initialized yet :-|
		return ''
	}
	mut exepath := args[0]
	$if windows {
		if !exepath.contains('.exe') {
			exepath += '.exe'
		}
	}
	if !is_abs_path(exepath) {
		other_separator := $if windows { '/' } $else { '\\' }
		rexepath := exepath.replace(other_separator, path_separator)
		if rexepath.contains(path_separator) {
			exepath = join_path_single(wd_at_startup, exepath)
		} else {
			// no choice but to try to walk the PATH folders :-| ...
			foundpath := find_abs_path_of_executable(exepath) or { '' }
			if foundpath != '' {
				exepath = foundpath
			}
		}
	}
	exepath = real_path(exepath)
	return exepath
}

// cp_all will recursively copy `src` to `dst`, optionally overwriting files or dirs in `dst`.
// On Unix, symbolic links encountered inside a directory are copied with their original
// target text. A link passed as src is resolved before copying.
// If the source is missing, the error includes its path.
// On Windows, a name after `\\?\` is taken as it is: `\\?\C:\a.` is `a.`, where `C:\a.` is `a`.
pub fn cp_all(src string, dst string, overwrite bool) ! {
	source_path := real_path_keep_prefix(src)
	dest_path := real_path_keep_prefix(dst)
	if !exists(source_path) {
		return error("Source path doesn't exist: ${src}")
	}
	// single file copy
	if !is_dir(source_path) {
		fname := file_name(source_path)
		adjusted_path := if is_dir(dest_path) {
			join_path_single(dest_path, fname)
		} else {
			dest_path
		}
		if exists(adjusted_path) && same_file(source_path, adjusted_path)! {
			return error('cp_all: source and destination are the same file')
		}
		if exists(adjusted_path) {
			if overwrite {
				rm(adjusted_path)!
			} else {
				return error('Destination file path already exist')
			}
		}
		cp(source_path, adjusted_path)!
		return
	}
	if !exists(dest_path) {
		mkdir(dest_path)!
	}
	if !is_dir(dest_path) {
		return error('Destination path is not a valid directory')
	}
	files := ls(source_path)!
	for file in files {
		sp := join_path_single(source_path, file)
		dp := join_path_single(dest_path, file)
		$if !windows && !js {
			if is_link(sp) {
				// Preserve relative and dangling targets before is_dir follows the link.
				target := readlink(sp)!
				if exists(dp) || is_link(dp) {
					if !overwrite || (is_dir(dp) && !is_link(dp)) {
						return error('Destination file path already exist')
					}
					rm(dp)!
				}
				symlink(target, dp)!
				continue
			}
		}
		if is_dir(sp) {
			if !exists(dp) {
				mkdir(dp)!
			}
		}
		cp_all(sp, dp, overwrite) or {
			// A failed attempt to remove a nonempty destination must not hide the
			// error that actually stopped the copy.
			copy_error := err
			rmdir(dp) or {}
			return copy_error
		}
	}
}

@[params]
pub struct MvParams {
pub:
	overwrite bool = true
}

// mv_by_cp copies files or folders from `source` to `target`.
// If copying is successful, `source` is deleted.
// It may be used when the paths are not on the same mount/partition.
pub fn mv_by_cp(source string, target string, opts MvParams) ! {
	cp_all(source, target, opts.overwrite)!
	// What is deleted has to be what cp_all read.
	copied := full_path_keep_prefix(source)
	if is_dir(copied) {
		rmdir_all(copied)!
		return
	}
	rm(copied)!
}

// mv moves `source` into an existing directory or renames it to `target`.
// If renaming fails, mv falls back to copying and removing the source.
// A directory is copied under its original name inside an existing target directory.
pub fn mv(source string, target string, opts MvParams) ! {
	if !opts.overwrite && exists(target) {
		return error('target path already exist')
	}
	destination := if is_dir(target) {
		join_path_single(target.trim_right(path_separator), file_name(source.trim_right(path_separator)))
	} else {
		target
	}
	rename(source, destination) or {
		// cp_all appends the source name for files only.
		if is_dir(source) {
			if is_link(destination) {
				return err
			}
			mv_by_cp(source, destination, opts)!
		} else {
			mv_by_cp(source, target, opts)!
		}
	}
}

// read_lines reads the file in `path` into an array of lines.
@[manualfree]
pub fn read_lines(path string) ![]string {
	mut file := open(path)!
	defer {
		file.close()
	}
	return read_lines_from_open_file(mut file)
}

@[manualfree]
fn read_lines_from_open_file(mut file File) ![]string {
	mut buf := []u8{len: read_lines_chunk_size}
	mut lines := []string{}
	// `lines` is only appended to until it is returned.
	set_noslices(mut lines)
	mut line := strings.new_builder(read_lines_chunk_size)
	mut pending_cr := false
	for {
		nread := file.read(mut buf) or {
			// Free the boxed error on EOF. Other errors pass to the caller.
			at_end := err is Eof
			if at_end {
				unsafe { err.free() }
				break
			}
			unsafe {
				buf.free()
				line.free()
				lines.free()
			}
			return err
		}
		if nread <= 0 {
			break
		}
		mut segment_start := 0
		for i := 0; i < nread; i++ {
			c := buf[i]
			if pending_cr {
				pending_cr = false
				if c == `\n` {
					segment_start = i + 1
					continue
				}
			}
			if c == `\n` || c == `\r` {
				if i > segment_start {
					line << buf[segment_start..i]
				}
				lines << line.str()
				segment_start = i + 1
				pending_cr = c == `\r`
			}
		}
		if segment_start < nread {
			line << buf[segment_start..nread]
		}
	}
	if line.len > 0 {
		lines << line.str()
	}
	unsafe {
		buf.free()
		line.free()
	}
	// The caller may slice `lines`.
	clear_noslices(mut lines)
	return lines
}

// write_lines writes the given array of `lines` to `path`.
// The lines are separated by `\n`. Errors include failures to flush buffered output.
pub fn write_lines(path string, lines []string) ! {
	mut f := create(path)!
	defer {
		f.close()
	}
	for line in lines {
		f.writeln(line)!
	}
	$if !js && !freestanding && !syscalls {
		f.close_after_write()!
	}
}

// sigint_to_signal_name will translate `si` signal integer code to it's string code representation.
pub fn sigint_to_signal_name(si int) string {
	// POSIX signals:
	match si {
		1 { return 'SIGHUP' }
		2 { return 'SIGINT' }
		3 { return 'SIGQUIT' }
		4 { return 'SIGILL' }
		6 { return 'SIGABRT' }
		8 { return 'SIGFPE' }
		9 { return 'SIGKILL' }
		11 { return 'SIGSEGV' }
		13 { return 'SIGPIPE' }
		14 { return 'SIGALRM' }
		15 { return 'SIGTERM' }
		else {}
	}

	$if linux {
		// From `man 7 signal` on linux:
		match si {
			// TODO: dependent on platform
			// works only on x86/ARM/most others
			10 { // , 30, 16
				return 'SIGUSR1'
			}
			12 { // , 31, 17
				return 'SIGUSR2'
			}
			17 { // , 20, 18
				return 'SIGCHLD'
			}
			18 { // , 19, 25
				return 'SIGCONT'
			}
			19 { // , 17, 23
				return 'SIGSTOP'
			}
			20 { // , 18, 24
				return 'SIGTSTP'
			}
			21 { // , 26
				return 'SIGTTIN'
			}
			22 { // , 27
				return 'SIGTTOU'
			}
			// /////////////////////////////
			5 {
				return 'SIGTRAP'
			}
			7 {
				return 'SIGBUS'
			}
			else {}
		}
	}
	return 'unknown'
}

// rmdir_all recursively removes the specified directory.
// It continues after deletion errors and returns the first error's message and code.
pub fn rmdir_all(path string) ! {
	if is_link(path) {
		// A symlinked root is never traversed: unlinking the link mirrors
		// `rm -rf`, which errors on nothing and leaves the target's contents
		// untouched. Without this guard, `ls(path)` enumerated the target
		// through the link and deleted everything reachable from it before
		// the trailing `rmdir(path)` failed with `Not a directory`.
		rm(path)!
		return
	}
	items := ls(path)!
	// Report the first failure, not the last. The last is almost always the
	// closing `rmdir(path)` on Windows, which fails with ERROR_DIR_NOT_EMPTY
	// once any deletion above it was refused, and that message names neither
	// the file that failed nor the reason.
	mut failed := false
	mut first_msg := ''
	mut first_code := -1
	for item in items {
		fullpath := join_path_single(path, item)
		if is_dir(fullpath) && !is_link(fullpath) {
			rmdir_all(fullpath) or {
				if !failed {
					failed = true
					first_msg = err.msg()
					first_code = err.code()
				}
			}
		} else {
			rm(fullpath) or {
				if !failed {
					failed = true
					first_msg = err.msg()
					first_code = err.code()
				}
			}
		}
	}
	rmdir(path) or {
		if !failed {
			failed = true
			first_msg = err.msg()
			first_code = err.code()
		}
	}
	if failed {
		return error_with_code(first_msg, first_code)
	}
}

// is_dir_empty will return a `bool` whether or not `path` is empty.
// Note that it will return `true` if `path` does not exist.
@[manualfree]
pub fn is_dir_empty(path string) bool {
	items := ls(path) or { return true }
	res := items.len == 0
	unsafe { items.free() }
	return res
}

// file_ext will return the part after the last occurrence of `.` in `path`.
// The `.` is included.
// Examples:
// ```v
// assert os.file_ext('file.v') == '.v'
// assert os.file_ext('.ignore_me') == ''
// assert os.file_ext('.') == ''
// ```
pub fn file_ext(opath string) string {
	if opath.len < 3 {
		return ''
	}
	path := file_name(opath)
	pos := path.last_index_u8(`.`)
	if pos == -1 {
		return ''
	}
	if pos + 1 >= path.len || pos == 0 {
		return ''
	}
	return path[pos..]
}

// backslash_separates returns true when `\` separates the elements of `path`, as `/` always does.
// On Windows it does, so a path may mix both separators. On other systems `\` is a valid file
// name character, and it separates only in a path that has no `/` at all, so that a Windows
// style path like `v\vlib\os` is split in the same way on every system.
fn backslash_separates(path string) bool {
	$if windows {
		return true
	}
	return !path.contains_u8(fslash)
}

// last_separator_index returns the index of the last path separator in `path[..end]`, or -1
// when it has none. The last element of the path starts right after it. `/` is always a
// separator, `\` is one when `bslash_separates` is true (see backslash_separates).
@[direct_array_access]
fn last_separator_index(path string, end int, bslash_separates bool) int {
	for i := end - 1; i >= 0; i-- {
		c := path[i]
		if c == fslash || (bslash_separates && c == bslash) {
			return i
		}
	}
	return -1
}

// dir returns all but the last element of path, typically the path's directory.
// After dropping the final element, trailing slashes are removed.
// If the path is empty, dir returns ".". If the path consists entirely of separators,
// dir returns a single separator.
// The returned path does not end in a separator unless it is the root directory.
// On Windows both `/` and `\` separate path elements. On other systems `\` does so only in
// a path that has no `/`.
pub fn dir(path string) string {
	if path == '' {
		return '.'
	}
	bslash_separates := backslash_separates(path)
	pos := last_separator_index(path, path.len, bslash_separates)
	if pos == -1 {
		return '.'
	}
	mut end := pos
	for end > 0 && (path[end - 1] == fslash || (bslash_separates && path[end - 1] == bslash)) {
		end--
	}
	if end == 0 {
		return path[..1]
	}
	return path[..end]
}

// base returns the last element of path.
// Trailing path separators are removed before extracting the last element.
// If the path is empty, base returns ".". If the path consists entirely of separators, base returns a
// single separator.
// On Windows both `/` and `\` separate path elements. On other systems `\` does so only in
// a path that has no `/`.
pub fn base(path string) string {
	if path == '' {
		return '.'
	}
	bslash_separates := backslash_separates(path)
	mut end := path.len
	for end > 0 && (path[end - 1] == fslash || (bslash_separates && path[end - 1] == bslash)) {
		end--
	}
	if end == 0 {
		return path[..1]
	}
	pos := last_separator_index(path, end, bslash_separates)
	return path[pos + 1..end]
}

// file_name will return all characters found after the last path separator.
// file extension is included.
// On Windows both `/` and `\` separate path elements. On other systems `\` does so only in
// a path that has no `/`.
pub fn file_name(path string) string {
	pos := last_separator_index(path, path.len, backslash_separates(path))
	return path[pos + 1..]
}

// split_path will split `path` into (`dir`,`filename`,`ext`).
// On Windows both `/` and `\` separate path elements. On other systems `\` does so only in
// a path that has no `/`.
// Examples:
// ```v
// dir,filename,ext := os.split_path('/usr/lib/test.so')
// assert [dir,filename,ext] == ['/usr/lib','test','.so']
// ```
pub fn split_path(path string) (string, string, string) {
	if path == '' {
		return '.', '', ''
	} else if path == '.' {
		return '.', '', ''
	} else if path == '..' {
		return '..', '', ''
	}

	pos := last_separator_index(path, path.len, backslash_separates(path))
	mut dir_path := '.'
	if pos == 0 {
		dir_path = path[..1]
	} else if pos > 0 {
		dir_path = path[..pos]
	}
	// A path that ends with a separator has an empty file name.
	fname := path[pos + 1..]
	pos_ext := fname.last_index_u8(`.`)
	if pos_ext == -1 || pos_ext == 0 || pos_ext + 1 >= fname.len {
		return dir_path, fname, ''
	}
	return dir_path, fname[..pos_ext], fname[pos_ext..]
}

// input_opt returns a one-line string from stdin, after printing a prompt.
// Returns `none` in case of an error (end of input).
pub fn input_opt(prompt string) ?string {
	print(prompt)
	flush()
	res := get_raw_line()
	if res.len > 0 {
		return res.trim_right('\r\n')
	}
	return none
}

// input returns a one-line string from stdin, after printing a prompt.
// Returns `<EOF>` in case of an error (end of input).
pub fn input(prompt string) string {
	res := input_opt(prompt) or { return '<EOF>' }
	return res
}

// get_line returns a one-line string from stdin, removing its CRLF or LF line ending.
pub fn get_line() string {
	str := get_raw_line()
	return str.trim_right('\r\n')
}

// get_lines returns an array of strings read from stdin.
// reading is stopped when an empty line is read.
pub fn get_lines() []string {
	mut line := ''
	mut inputstr := []string{}
	for {
		line = get_line()
		if line.len <= 0 {
			break
		}
		line = line.trim_space()
		inputstr << line
	}
	return inputstr
}

// get_lines_joined returns a string of the values read from stdin.
// reading is stopped when an empty line is read.
pub fn get_lines_joined() string {
	return get_lines().join('')
}

// get_raw_lines reads *all* input lines from stdin, as an array of strings.
// Note: unlike os.get_lines, empty lines (that contain only `\r\n` or `\n`),
// will be present in the output.
// Reading is stopped, only on EOF of stdin.
pub fn get_raw_lines() []string {
	mut line := ''
	mut lines := []string{}
	for {
		line = get_raw_line()
		if line.len <= 0 {
			break
		}
		lines << line
	}
	return lines
}

// get_raw_lines_joined reads *all* input lines from stdin.
// It returns them as one large string. Note: unlike os.get_lines_joined,
// empty lines (that contain only `\r\n` or `\n`), will be present in
// the output.
// Reading is stopped, only on EOF of stdin.
pub fn get_raw_lines_joined() string {
	return get_raw_lines().join('')
}

// get_trimmed_lines reads *all* input lines from stdin, as an array of strings.
// The ending new line characters `\r` and `\n`, are removed from each line.
// Note: unlike os.get_lines, empty lines will be present in the output as empty strings ''.
// Reading is stopped, only on EOF of stdin.
pub fn get_trimmed_lines() []string {
	mut lines := []string{}
	for {
		mut line := get_raw_line()
		if line.len <= 0 {
			break
		}
		mut end := line.len
		if end > 0 && line[end - 1] == `\n` {
			end--
		}
		if end > 0 && line[end - 1] == `\r` {
			end--
		}
		lines << line#[..end]
	}
	return lines
}

// user_os returns the current user's operating system name.
pub fn user_os() string {
	$if linux {
		return 'linux'
	}
	$if ios {
		return 'ios'
	}
	$if macos {
		return 'macos'
	}
	$if windows {
		return 'windows'
	}
	$if freebsd {
		return 'freebsd'
	}
	$if openbsd {
		return 'openbsd'
	}
	$if netbsd {
		return 'netbsd'
	}
	$if dragonfly {
		return 'dragonfly'
	}
	$if android {
		return 'android'
	}
	$if termux {
		return 'termux'
	}
	$if solaris {
		return 'solaris'
	}
	$if qnx {
		return 'qnx'
	}
	$if haiku {
		return 'haiku'
	}
	$if serenity {
		return 'serenity'
	}
	//$if plan9 {
	//	return 'plan9'
	//}
	$if vinix {
		return 'vinix'
	}
	$if wasm32_emscripten {
		return 'wasm32_emscripten'
	}
	if getenv('TERMUX_VERSION') != '' {
		return 'termux'
	}
	return 'unknown'
}

fn parse_wmic_user_names(output string) []string {
	mut users := []string{}
	mut first_row := true
	for line in output.split_into_lines() {
		name := line.trim_space()
		if name == '' {
			continue
		}
		if first_row {
			first_row = false
			if name == 'Name' {
				continue
			}
		}
		users << name
	}
	return users
}

fn parse_passwd_user_names(lines []string) []string {
	mut users := []string{cap: lines.len}
	for line in lines {
		trimmed := line.trim_space()
		if trimmed == '' || trimmed.starts_with('#') {
			continue
		}
		end_name := trimmed.index(':') or { trimmed.len }
		users << trimmed[0..end_name]
	}
	return users
}

// user_names returns an array containing the names of all users on the system.
pub fn user_names() ![]string {
	$if windows {
		result := exec(['wmic', 'useraccount', 'get', 'name'])
		if result.exit_code != 0 {
			return error('Failed to get user names. Exited with code ${result.exit_code}: ${result.output}')
		}
		return parse_wmic_user_names(result.output)
	} $else {
		return parse_passwd_user_names(read_lines('/etc/passwd')!)
	}
}

// home_dir returns the path to the current user's home directory.
pub fn home_dir() string {
	$if windows {
		return getenv('USERPROFILE')
	} $else {
		return getenv('HOME')
	}
}

// expand_tilde_to_home expands the character `~` in `path` to the user's home directory.
// See also `home_dir()`.
pub fn expand_tilde_to_home(path string) string {
	if path == '~' {
		hdir := home_dir()
		return hdir.trim_right(path_separator)
	}
	source := '~' + path_separator
	if path.starts_with(source) {
		hdir := home_dir()
		trimmed := hdir.trim_right(path_separator)
		final := trimmed + path_separator
		result := path.replace_once(source, final)
		return result
	}
	return path
}

// write_file writes `text` data to a file with the given `path`.
// If `path` already exists, it will be overwritten. A write or close error may leave a partial file.
pub fn write_file(path string, text string) ! {
	$if freestanding || syscalls {
		// The synchronous write borrows the immutable string buffer.
		fsys_write_file(path, unsafe { text.str.vbytes(text.len) })!
		return
	}
	$if !freestanding && !syscalls {
		$if vlibc ? {
			// The synchronous write borrows the immutable string buffer.
			e := vlibc_write_file(path, unsafe { text.str.vbytes(text.len) })
			if e != .enoerror {
				return error_with_code('write_file failed: ${e}', int(e))
			}
			return
		} $else {
			mut f := create(path)!
			defer {
				f.close()
			}
			unsafe { f.write_full_buffer(text.str, uint(text.len))! }
			$if !js {
				f.close_after_write()!
			}
		}
	}
}

pub struct ExecutableNotFoundError {
	Error
}

pub fn (err ExecutableNotFoundError) msg() string {
	return 'os: failed to find executable'
}

fn error_failed_to_find_executable() IError {
	return &ExecutableNotFoundError{}
}

// executable_suffixes_for returns the suffixes to try for `exe_name`, in order.
// A name that already carries an executable extension (`cmd.exe`, `tool.bat`,
// `prog.com`) is tried exactly and nothing else, so that a `cmd.exe.exe` in a
// directory searched earlier cannot shadow the spelling that was asked for -
// `CreateProcessW` never appends an extension to such a name. Any other name,
// including one with a dot that is not an extension (`python3.12`), gets the
// usual suffixes.
fn executable_suffixes_for(exe_name string) []string {
	ext := file_ext(exe_name).to_lower_ascii()
	if ext != '' && ext in executable_suffixes {
		return ['']
	}
	// Return a copy: callers own the array, and with -ownership they free it.
	return executable_suffixes.clone()
}

fn find_abs_path_of_executable_in_path_env(exe_name string, env_path string) !string {
	for suffix in executable_suffixes_for(exe_name) {
		fexepath := exe_name + suffix
		if is_abs_path(fexepath) {
			// An absolute name is not searched for. A suffix is only added when it names
			// a file (Windows `C:/tcc/tcc` is `C:/tcc/tcc.exe`, not a missing `tcc.com`);
			// otherwise the name is returned as it was given.
			if suffix == '' || is_file(fexepath) {
				return fexepath
			}
			continue
		}
		if fexepath.contains(path_separator) {
			if is_file(fexepath) && is_executable(fexepath) {
				return abs_path(fexepath)
			}
			continue
		}
		mut res := ''
		paths := env_path.split(path_delimiter)
		for p in paths {
			found_abs_path := join_path_single(p, fexepath)
			$if trace_find_abs_path_of_executable ? {
				dump(found_abs_path)
			}
			if is_file(found_abs_path) && is_executable(found_abs_path) {
				res = found_abs_path
				break
			}
		}
		if res.len > 0 {
			return abs_path(res)
		}
	}
	return error_failed_to_find_executable()
}

// find_abs_path_of_executable searches the environment PATH for the absolute path of the given executable name.
pub fn find_abs_path_of_executable(exe_name string) !string {
	if exe_name == '' {
		return error('expected non empty `exe_name`')
	}
	return find_abs_path_of_executable_in_path_env(exe_name, getenv('PATH'))
}

// exists_in_system_path returns `true` if `prog` exists in the system's PATH.
pub fn exists_in_system_path(prog string) bool {
	path := find_abs_path_of_executable(prog) or { return false }
	return is_file(path) && is_executable(path)
}

// is_file returns a `bool` indicating whether the given `path` is a file.
pub fn is_file(path string) bool {
	return exists(path) && !is_dir(path)
}

// join_path joins any number of path elements into a single path, separating
// them with a platform-specific path_separator. Empty elements are ignored.
// Windows platform output will rewrite forward slashes to backslash.
// An absolute first nonempty element retains its root when base is empty.
// A component naming only the current directory remains `.`.
// Consider looking at the unit tests in os_test.v for semi-formal API.
@[manualfree]
pub fn join_path(base string, dirs ...string) string {
	// TODO: fix freeing of `dirs` when the passed arguments are variadic,
	// but do not free the arr, when `os.join_path(base, ...arr)` is called.
	mut sb := strings.new_builder(base.len + dirs.len * 50)
	defer {
		unsafe { sb.free() }
	}
	write_path_base(mut sb, base)
	for d in dirs {
		append_path_component(mut sb, d)
	}
	normalize_path_in_builder(mut sb)
	mut res := sb.str()
	if base == '' && res.starts_with('.${path_separator}') {
		res = if res.len == 2 { '.' } else { res[2..] }
	}
	return res
}

// join_path_single appends the `elem` after `base`, separated with a
// platform-specific path_separator. Empty elements are ignored.
// An absolute elem retains its root when base is empty.
// An elem naming only the current directory remains `.`.
@[direct_array_access; manualfree]
pub fn join_path_single(base string, elem string) string {
	// TODO: deprecate this and make it `return os.join_path(base, elem)`,
	// when freeing variadic args vs ...arr is solved in the compiler
	//
	// Most calls join two parts that need no change besides the separators at
	// the end of `base` and at the start of `elem`: the result is then the rest
	// of `base`, one separator and the rest of `elem`. One scan of the two parts
	// decides that. Everything else takes the general way below.
	sep := path_separator[0]
	mut base_len := base.len
	for base_len > 0 && (base[base_len - 1] == `/` || base[base_len - 1] == `\\`) {
		base_len--
	}
	mut elem_start := 0
	for elem_start < elem.len && (elem[elem_start] == `/` || elem[elem_start] == `\\`) {
		elem_start++
	}
	mut plain := base_len > 0 && elem.len > 0
	// `a/.` and `./b` would join to `a/./b`, which is `a/b`.
	if base_len > 1 && base[base_len - 1] == `.` && base[base_len - 2] == sep {
		plain = false
	}
	if elem_start + 1 < elem.len && elem[elem_start] == `.` && elem[elem_start + 1] == sep {
		plain = false
	}
	if plain && path_part_joins_unchanged(base, 0, base_len)
		&& path_part_joins_unchanged(elem, elem_start, elem.len) {
		elem_len := elem.len - elem_start
		res_len := base_len + 1 + elem_len
		unsafe {
			// The bytes come from the two strings, and nothing else refers to them.
			mut res := malloc_noscan(res_len + 1)
			vmemcpy(res, base.str, base_len)
			res[base_len] = sep
			vmemcpy(res + base_len + 1, elem.str + elem_start, elem_len)
			res[res_len] = 0
			return tos(res, res_len)
		}
	}
	mut sb := strings.new_builder(base.len + elem.len + 1)
	defer {
		unsafe { sb.free() }
	}
	write_path_base(mut sb, base)
	append_path_component(mut sb, elem)
	normalize_path_in_builder(mut sb)
	mut res := sb.str()
	if base == '' && res.starts_with('.${path_separator}') {
		res = if res.len == 2 { '.' } else { res[2..] }
	}
	return res
}

// path_part_joins_unchanged reports whether normalize_path_in_builder leaves the
// bytes of `path` from `start` up to `end` as they are: there is no separator of
// the other platform among them, no two separators in a row, and no `.` between
// two separators.
@[direct_array_access]
fn path_part_joins_unchanged(path string, start int, end int) bool {
	sep := path_separator[0]
	other := if sep == `/` { `\\` } else { `/` }
	for i := start; i < end; i++ {
		c := path[i]
		if c == other {
			return false
		}
		if c == sep && i + 1 < end {
			next := path[i + 1]
			if next == sep || (next == `.` && i + 2 < end && path[i + 2] == sep) {
				return false
			}
		}
	}
	return true
}

@[manualfree]
fn write_path_base(mut sb strings.Builder, base string) {
	sbase := base.trim_right('\\/')
	defer {
		unsafe { sbase.free() }
	}
	sb.write_string(sbase)
	if sbase == '' && base != '' {
		sb.write_string(path_separator)
		$if windows {
			if base.len == 2 {
				sb.write_string(path_separator)
			}
		}
	}
	$if windows {
		// A drive root, including a device-prefixed drive, needs its separator.
		if sbase.ends_with(':') && sbase.len < base.len {
			sb.write_string(path_separator)
		}
	}
}

@[manualfree]
fn append_path_component(mut sb strings.Builder, component string) {
	if component == '' {
		return
	}
	if sb.len > 0 {
		if sb[sb.len - 1] !in [`/`, `\\`] {
			sb.write_string(path_separator)
		}
		trimmed := component.trim_left('\\/')
		defer {
			unsafe { trimmed.free() }
		}
		sb.write_string(trimmed)
		return
	}
	sb.write_string(component)
}

// normalize_path_in_builder rewrites the separators of the other platform and
// removes `//` and `/./`. path_part_joins_unchanged tells which paths it leaves
// as they are, for the short way of join_path_single: a rule added here has to
// be added there.
@[direct_array_access]
fn normalize_path_in_builder(mut sb strings.Builder) {
	mut fs := `\\`
	mut rs := `/`
	$if windows {
		fs = `/`
		rs = `\\`
	}
	for idx in 0 .. sb.len {
		unsafe {
			if sb[idx] == fs {
				sb[idx] = rs
			}
		}
	}
	mut idx := 0
	$if windows {
		// Preserve the two separators introducing a UNC or device path.
		if sb.len >= 2 && sb[0] == rs && sb[1] == rs && (sb.len == 2 || sb[2] != rs) {
			idx = 2
		}
	}
	for idx < sb.len {
		if idx + 2 < sb.len && sb[idx] == rs && sb[idx + 1] == `.` && sb[idx + 2] == rs {
			unsafe {
				// let `/foo/./bar.txt` become `/foo/bar.txt` in place
				for j := idx + 1; j < sb.len - 2; j++ {
					sb[j] = sb[j + 2]
				}
				sb.len -= 2
			}
			continue
		}
		if idx + 1 < sb.len && sb[idx] == rs && sb[idx + 1] == rs {
			unsafe {
				// let `/foo//bar.txt` become `/foo/bar.txt` in place
				for j := idx + 1; j < sb.len - 1; j++ {
					sb[j] = sb[j + 1]
				}
				sb.len -= 1
			}
			continue
		}
		idx++
	}
}

@[params]
pub struct WalkParams {
pub:
	hidden bool
}

// walk_ext returns a recursive list of all files in `path` ending with `ext`.
// The files of each directory come in the order of `os.ls`, which is not sorted and differs
// between platforms and filesystems. Call `.sort()` on the result when a stable order is needed.
// On Windows, what an entry below `path` is comes from the listing of its directory, as in
// `os.walk`: an entry that was listed as a file or as a link is not entered, also when it has
// been replaced by a directory before the walk reaches it, and a directory that was replaced by
// a link is not entered. `path` itself is read by its name, and is entered when it is a link
// to a directory. An entry below `path` whose name ends in a space is read as itself: a
// directory `x ` is listed, and a file `x ` beside a directory `x` is returned.
// For listing only one level deep, see: `os.ls`
pub fn walk_ext(path string, ext string, opts WalkParams) []string {
	mut res := []string{}
	// `res` is only appended to until it is returned.
	set_noslices(mut res)
	$if windows && !js {
		walk_ext_windows(path, ext, mut res, opts)
	} $else {
		impl_walk_ext(path, ext, mut res, opts)
	}
	// The caller may slice `res`.
	clear_noslices(mut res)
	return res
}

@[manualfree]
fn impl_walk_ext(path string, ext string, mut out []string, opts WalkParams) {
	if !is_dir(path) {
		return
	}
	mut files := ls(path) or {
		// The directory is skipped, so nothing else owns the error.
		unsafe { err.free() }
		return
	}
	// `prefix` is always a new string, and `files[i]` is read in place: a local for
	// either would be cloned by `-autofree`, and not freed in a `@[manualfree]` function.
	prefix := if path.ends_with(path_separator) { path.clone() } else { path + path_separator }
	for i in 0 .. files.len {
		if !opts.hidden && files[i].starts_with('.') {
			continue
		}
		p := prefix + files[i]
		if is_dir(p) && !is_link(p) {
			impl_walk_ext(p, ext, mut out, opts)
		} else if files[i].ends_with(ext) {
			// `out` owns `p` from here on.
			out << p
			continue
		}
		unsafe { p.free() }
	}
	unsafe {
		prefix.free()
		files.free()
	}
}

// walk traverses the given directory `path`.
// When a file is encountered, it will call the callback `f` with current file as argument.
// A link is passed to `f` too, and is not followed, also when it leads to a directory.
// Except on Windows and Linux, whether a directory is a link is looked up right before the walk
// lists it, so a directory that another process replaces by a link between that lookup and the
// listing is still entered.
// The entries of each directory are visited in the order of `os.ls`, which is not sorted and
// differs between platforms and filesystems. For a walk in lexical order, see: `os.walk_dir`
// On Windows, what an entry is comes from the listing of its directory. Only what was listed
// as a directory is opened, without following a link, and what was opened is then asked what
// it is and listed, so a directory that was replaced by a link is not entered. On a file system
// that can not list a directory through what was opened, the directory is listed by its name
// once it has said that it is no link, and is entered when it is replaced by a link right then,
// as on systems other than Windows and Linux. An entry that
// was listed as a file or as a link is passed to `f` and not entered, also when the callback
// or another process has replaced it by a directory before the walk reaches it, and also when
// its name ends in a dot or a space and a directory has that name without the ending.
// A directory, the root included, is opened under its name with a separator after it, so a
// directory that has the name of a device, such as `NUL` or `CON`, and one whose name ends
// in a space, is entered like any other.
// A root that is only separators, such as `\` or `/`, is not walked.
// On Linux, what an entry is comes from the listing of its directory too, where the file system
// says it there. What was listed as a directory is opened without following a link, so a
// directory that was replaced by a link is not entered. An entry that was listed as a file or
// as a link is passed to `f` and not entered, also when it has been replaced by a directory
// before the walk reaches it. An entry whose kind the listing does not say is looked up by name,
// as on other systems, and is entered when it is a directory by then.
// On Windows and on Linux, that a link is not followed holds for the directory that is opened.
// A directory is opened by its path, so when a directory above it is replaced by a link while
// its entries are still to be visited, the walk goes through that link, as on other systems.
// Note: walk can be called even for deeply nested folders,
// since it does not recurse, but processes them iteratively.
// For listing only one level deep, see: `os.ls`
pub fn walk(path string, f fn (string)) {
	$if windows && !js {
		walk_windows(path, f)
		return
	}
	$if linux && !js && !freestanding && !syscalls {
		walk_linux(path, f)
		return
	}
	if path == '' {
		return
	}
	if !is_dir(path) {
		return
	}
	mut remaining := []string{cap: 1000}
	cleaned := path.trim_right(path_separator)
	$if windows {
		remaining << cleaned.replace('/', '\\')
	} $else {
		remaining << cleaned
	}
	for remaining.len > 0 {
		cpath := remaining.pop()
		pkind := kind_of_existing_path(cpath)
		if pkind.is_link || !pkind.is_dir {
			f(cpath)
			continue
		}
		mut files := ls(cpath) or { continue }
		for idx := files.len - 1; idx >= 0; idx-- {
			remaining << cpath + path_separator + files[idx]
		}
	}
}

// WalkDirAction tells walk_dir what to do after its callback returns.
pub enum WalkDirAction {
	proceed  // carry on with the next entry
	skip_dir // do not descend into the directory that was just reported
	stop     // end the walk
}

// WalkDirEntry describes one entry visited by walk_dir.
pub struct WalkDirEntry {
pub:
	name   string // the entry's base name, without any directory part
	is_dir bool   // true for a directory; symlinks are reported, never followed
	typ    FileType
	err    ?IError // why the entry could not be read or listed; none when it could
}

// WalkDirPending is a path that walk_dir still has to visit.
struct WalkDirPending {
	path string
	// name is the name its directory listed it under, which the siblings are sorted by. It can
	// differ from the last part of `path`: joining a name into a path rewrites a `\` in it to `/`
	// on systems other than Windows.
	name string
	// listed says that `typ` is what the listing of its directory said the entry is, so that
	// the entry is not looked up. It is false for the root of a walk, and for every entry
	// where a listing gives names alone, which is every system but Windows.
	listed bool
	typ    FileType
}

// WalkDirFn is the callback type for walk_dir.
// `entry.err` is set in two cases, so a callback should look at it before relying
// on the other fields:
// - an entry that cannot be stat'ed is reported once, with `is_dir` and `typ` left
//   at their zero values, so it is never descended into;
// - a directory that was reported normally but then cannot be listed is reported
//   a second time, with `err` set and `is_dir` and `typ` still describing the
//   directory. Returning `.stop` from that second report ends the walk; anything
//   else carries on with the directory's next sibling.
pub type WalkDirFn = fn (path string, entry WalkDirEntry) WalkDirAction

// walk_dir traverses the directory tree rooted at `root` and calls `cb` for
// every entry, directories included, in lexical order. It is the counterpart of
// Go's filepath.WalkDir.
//
// Returning `.skip_dir` leaves the directory that was just reported unread,
// which is what makes pruning a large tree possible; on a non-directory it has no
// effect. Returning `.stop` ends the walk immediately, and walk_dir then returns
// no error. An entry that cannot be read, or a directory that cannot be listed,
// is reported through `entry.err` (see WalkDirFn) rather than aborting the walk,
// and walk_dir itself only fails when `root` is empty; a missing `root` is
// reported to the callback.
//
// Symlinks are reported but never followed, and that includes a symlinked `root`;
// pass `os.real_path(root)` to walk the directory it points to.
//
// On Windows, what an entry below `root` is comes from the listing of its directory, so it is
// not looked up, and arrives with no error: a link of any kind is reported as a symbolic link,
// also one that leads nowhere. An entry that was listed as a file or as a link is not entered
// when it has been replaced by a directory before the walk reaches it, and a directory that is
// replaced by a link once it was reported is not entered. `root` itself is looked up by name.
// A directory is opened under its name with a separator after it, as `os.walk` opens it, so a
// space at the end of its name stays a part of it. A dot at the end does not: Windows reads
// `x.` there as `x`, so such a directory is listed as the entry `x` beside it, as in `os.walk`.
// A directory below `root` that can not be listed is reported as a directory, then again with
// the error of its open or its listing: error_code_notdir when what Windows finds under its name
// is no directory, error_code_noent when Windows gave ERROR_FILE_NOT_FOUND or
// ERROR_PATH_NOT_FOUND, and otherwise the code Windows gave. Its message is not the one `ls`
// gives.
//
// Like walk, walk_dir iterates rather than recurses, so tree depth costs no stack.
//
// Example:
// ```v
// os.walk_dir('/srv/app', fn (path string, entry os.WalkDirEntry) os.WalkDirAction {
//     if err := entry.err {
//         eprintln('skipping ${path}: ${err}')
//         return .proceed
//     }
//     if entry.is_dir && entry.name == '.git' {
//         return .skip_dir
//     }
//     println(path)
//     return .proceed
// }) or { panic(err) }
// ```
pub fn walk_dir(root string, cb WalkDirFn) ! {
	if root == '' {
		return error('os: walk_dir needs a non-empty root path')
	}
	mut pending := []WalkDirPending{cap: 64}
	pending << WalkDirPending{
		path: norm_path(root)
	}
	for pending.len > 0 {
		cur := pending.pop()
		cpath := cur.path
		// Filled through locals and handed over in a single struct literal, so
		// that the public fields can stay read-only for callers.
		mut typ := cur.typ
		mut is_directory := typ == .directory
		mut entry_err := ?IError(none)
		if cur.listed {
			// The listing of its directory said what it is, so it is not looked up.
		} else if attr := lstat(cpath) {
			typ = attr.get_filetype()
			$if windows {
				// lstat follows reparse points there and never reports a link, so a
				// directory symlink or junction would otherwise be descended into.
				if kind_of_existing_path(cpath).is_link {
					typ = .symbolic_link
				}
			}
			is_directory = typ == .directory
		} else {
			// The entry could not be read, so is_dir stays false and a directory
			// is not descended into.
			entry_err = err
		}
		entry := WalkDirEntry{
			name:   file_name(cpath)
			typ:    typ
			is_dir: is_directory
			err:    entry_err
		}
		// Whether to descend into cpath, which a .skip_dir reply can veto.
		mut descend := true
		match cb(cpath, entry) {
			.stop {
				return
			}
			.skip_dir {
				descend = false
			}
			.proceed {}
		}
		if !descend || !entry.is_dir {
			continue
		}
		mut children := []WalkDirPending{}
		mut list_err := ?IError(none)
		$if windows && !js {
			children = walk_dir_children_windows(cpath, cur.listed) or {
				list_err = err
				[]WalkDirPending{}
			}
		} $else {
			names := ls(cpath) or {
				list_err = err
				[]string{}
			}
			for name in names {
				children << WalkDirPending{
					path: join_path_single(cpath, name)
					name: name
				}
			}
		}
		if err := list_err {
			// The directory could not be listed. Like Go's WalkDir, it is reported a
			// second time, as the directory it is, with the listing failure attached.
			if cb(cpath, WalkDirEntry{ ...entry, err: err }) == .stop {
				return
			}
			continue
		}
		// Sorted so the visit order is lexical rather than whatever order the
		// filesystem happened to hand back.
		children.sort(a.name < b.name)
		for i := children.len - 1; i >= 0; i-- {
			pending << children[i]
		}
	}
}

// FnWalkContextCB is used to define the callback functions, passed to os.walk_context.
pub type FnWalkContextCB = fn (voidptr, string)

// walk_with_context traverses the given directory `path`.
// For each encountered file *and* directory, it will call your `fcb` callback,
// passing it the arbitrary `context` in its first parameter,
// and the path to the file in its second parameter.
// A link is passed to `fcb` too, and is not followed, also when it leads to a directory.
// Except on Windows and Linux, whether a directory is a link is looked up right before the walk
// lists it, so a directory that another process replaces by a link between that lookup and the
// listing is still entered.
// The entries of each directory are visited in the order of `os.ls`, which is not sorted and
// differs between platforms and filesystems. For a walk in lexical order, see: `os.walk_dir`
// On Windows, what an entry is comes from the listing of its directory. Only what was listed
// as a directory is opened, without following a link, and what was opened is then asked what
// it is and listed, so a directory that was replaced by a link is not entered. On a file system
// that can not list a directory through what was opened, the directory is listed by its name
// once it has said that it is no link, and is entered when it is replaced by a link right then,
// as on systems other than Windows and Linux. An entry that
// was listed as a file or as a link is passed to `fcb` and not entered, also when the callback
// or another process has replaced it by a directory before the walk reaches it, also when `fcb`
// does so on being passed it, and also when
// its name ends in a dot or a space and a directory has that name without the ending.
// A directory, the root included, is opened under its name with a separator after it, so a
// directory that has the name of a device, such as `NUL` or `CON`, and one whose name ends
// in a space, is entered like any other.
// A root that is only separators, such as `\` or `/`, is not walked.
// On Linux, what an entry is comes from the listing of its directory too, where the file system
// says it there. What was listed as a directory is opened without following a link, so a
// directory that was replaced by a link is not entered. An entry that was listed as a file or
// as a link is passed to `fcb` and not entered, also when it has been replaced by a directory
// before the walk reaches it, or by `fcb` on being passed it. An entry whose kind the listing does
// not say is looked up by name, as on other systems, and is entered when it is a directory by then.
// On Windows and on Linux, that a link is not followed holds for the directory that is opened.
// A directory is opened by its path, so when a directory above it is replaced by a link while
// its entries are still to be visited, the walk goes through that link, as on other systems.
// Note: walk_with_context can be called even for deeply nested folders,
// since it does not recurse, but processes them iteratively.
// For listing only one level deep, see: `os.ls`
pub fn walk_with_context(path string, context voidptr, fcb FnWalkContextCB) {
	$if windows && !js {
		walk_with_context_windows(path, context, fcb)
		return
	}
	$if linux && !js && !freestanding && !syscalls {
		walk_with_context_linux(path, context, fcb)
		return
	}
	if path == '' {
		return
	}
	if !is_dir(path) {
		return
	}
	mut remaining := []string{cap: 1000}
	cleaned := path.trim_right(path_separator)
	$if windows {
		remaining << cleaned.replace('/', '\\')
	} $else {
		remaining << cleaned
	}
	mut loops := 0
	for remaining.len > 0 {
		loops++
		cpath := remaining.pop()
		// call `fcb` for everything, but the initial folder:
		if loops > 1 {
			fcb(context, cpath)
		}
		pkind := kind_of_existing_path(cpath)
		if pkind.is_link || !pkind.is_dir {
			continue
		}
		mut files := ls(cpath) or { continue }
		for idx := files.len - 1; idx >= 0; idx-- {
			remaining << cpath + path_separator + files[idx]
		}
	}
}

// log will print "os.log: "+`s` ...
pub fn log(s string) {
	println('os.log: ' + s)
}

@[params]
pub struct MkdirParams {
pub:
	mode u32 = 0o777 // note that the actual mode is affected by the process's umask
}

// mkdir_all creates all directories in `path`, allowing concurrent creation of the same directories.
// On Windows, the drive, share or volume that `path` starts with must exist, also after a `\\?\` or
// `\\.\` prefix. See mkdir for what `\\?\` changes. In a path that starts with a server or a prefix,
// several separators in a row count as one, also where mkdir gives an error for them.
pub fn mkdir_all(opath string, params MkdirParams) ! {
	if is_unc_tag_without_share(opath) {
		// Windows finds `\\?\UNC` as the network redirector device, so it must not count as an
		// existing folder. mkdir returns the error for it.
		return mkdir(opath, params)
	}
	if exists(opath) {
		if is_dir(opath) {
			return
		}
		return error('path `${opath}` already exists, and is not a folder')
	}
	other_separator := $if windows { '/' } $else { '\\' }
	root, path := split_network_root(opath.replace(other_separator, path_separator))
	mut p := if path.starts_with(path_separator) { root + path_separator } else { root }
	// A path that is only a root has one empty part, which is tried, so a missing root is an error.
	path_parts := path.trim_left(path_separator).split(path_separator)
	for subdir in path_parts {
		p += subdir + path_separator
		if exists(p) && is_dir(p) {
			continue
		}
		mkdir(p, params) or {
			if is_dir(p) {
				continue
			}
			return error_with_code('folder: ${p}, error: ${err.msg()}', err.code())
		}
	}
}

// split_network_root splits a Windows path that starts with two separators into the part that
// mkdir_all does not make and the rest. The first is `\\server\share`, or the prefix and the drive,
// share or volume after it, such as `\\?\C:` and `\\?\UNC\server\share`. It is the whole path when
// there is no such part, as in `\\server`. After the first two, separators in a row are returned as
// one, and none is left at the end. Every other path, and every path outside Windows, where
// `//server` is a plain folder, is returned as it is, after an empty root.
fn split_network_root(path string) (string, string) {
	$if windows {
		if path.len > 2 && starts_w_slash_slash(path) && !is_slash(path[2]) {
			tidy := r'\\' + path.split(path_separator).filter(it != '').join(path_separator)
			root_len := win_root_len(tidy)
			end := if root_len > 0 { root_len } else { tidy.len }
			return tidy[..end], tidy[end..]
		}
	}
	// Without the clone, code that calls this does not compile with -autofree.
	return '', path.clone()
}

fn create_folder_when_it_does_not_exist(path string) ! {
	if is_link(path) {
		return error('os: refusing symbolic link at ${path}')
	}
	if is_dir(path) {
		return
	}
	mut error_msg := ''
	for _ in 0 .. 10 {
		mkdir_all(path, mode: 0o700) or {
			if is_link(path) {
				return error('os: refusing symbolic link at ${path}')
			}
			if is_dir(path) {
				// A race had been won, and the `path` folder had been created, by another concurrent V program.
				return
			}
			error_msg = err.msg()
			sleep_ms(1) // wait a bit, before a retry, to let the other process finish its folder creation
			continue
		}
		break
	}
	if is_link(path) {
		return error('os: refusing symbolic link at ${path}')
	}
	if is_dir(path) {
		return
	}
	return error('os: cannot create ${path}: ${error_msg}')
}

// check_private_vtmp_dir verifies that an existing V temporary directory is a
// real directory owned by the current user and not accessible to others.
fn check_private_vtmp_dir(path string) ! {
	if is_link(path) {
		return error('os: refusing symbolic link at temporary directory ${path}')
	}
	st := lstat(path)!
	$if !windows {
		if st.mode & 0o170000 == 0o120000 {
			return error('os: refusing symbolic link at temporary directory ${path}')
		}
		if st.mode & 0o170000 != 0o040000 {
			return error('os: temporary directory ${path} is not a directory')
		}
		if st.uid != u32(getuid()) {
			return error('os: temporary directory ${path} is owned by another user')
		}
		if st.mode & 0o077 != 0 {
			chmod(path, 0o700) or {
				return error('os: cannot make temporary directory ${path} private: ${err}')
			}
		}
	} $else {
		// On Windows is_link covers both symbolic links and NTFS junctions
		// (FILE_ATTRIBUTE_REPARSE_POINT); TEMP is per-user by default.
		if st.mode & 0o170000 != 0 && st.mode & 0o170000 != 0o040000 {
			return error('os: temporary directory ${path} is not a directory')
		}
	}
}

fn xdg_home_folder(ename string, lpath string) string {
	xdg_folder := getenv(ename)
	xdg_dir := if xdg_folder != '' {
		xdg_folder
	} else {
		join_path_single(home_dir(), lpath)
	}
	create_folder_when_it_does_not_exist(xdg_dir) or { panic(err.msg()) }
	return xdg_dir
}

// cache_dir returns the path to a *writable* user-specific folder, suitable for writing non-essential data.
// See: https://specifications.freedesktop.org/basedir-spec/latest/ .
// There is a single base directory relative to which user-specific non-essential
// (cached) data should be written. This directory is defined by the environment
// variable `$XDG_CACHE_HOME`.
// `$XDG_CACHE_HOME` defines the base directory relative to which user specific
// non-essential data files should be stored. If `$XDG_CACHE_HOME` is either not set
// or empty, a default equal to `$HOME/.cache` should be used.
// Note: This function ensures that the returned directory exists and panics if directory creation fails.
pub fn cache_dir() string {
	return xdg_home_folder('XDG_CACHE_HOME', '.cache')
}

// data_dir returns the path to a *writable* user-specific folder, suitable for writing application data.
// On Windows, that is `%LocalAppData%`, or if that is not available,
// `%USERPROFILE%/AppData/Local`.
// On the rest, that is `$XDG_DATA_HOME`, or if that is not available,
// `$HOME/.local/share`.
// Note: This function ensures that the returned directory exists and panics if directory creation fails.
pub fn data_dir() string {
	$if windows {
		local_app_data := getenv('LocalAppData')
		if local_app_data != '' {
			create_folder_when_it_does_not_exist(local_app_data) or { panic(err.msg()) }
			return local_app_data
		}
		home := home_dir()
		if home != '' {
			path := join_path(home, 'AppData', 'Local')
			create_folder_when_it_does_not_exist(path) or { panic(err.msg()) }
			return path
		}
	}
	return xdg_home_folder('XDG_DATA_HOME', '.local/share')
}

// state_dir returns a *writable* folder user-specific folder.
// It is suitable for storing state data, that should persist between (application) restarts,
// but that is not important or portable enough to the user that it should be stored in os.data_dir().
// See: https://specifications.freedesktop.org/basedir-spec/latest/ .
// `$XDG_STATE_HOME` defines the base directory relative to which user-specific state files should be stored.
// If `$XDG_STATE_HOME` is either not set or empty, a default equal to
// `$HOME/.local/state should be used`.
// It may contain:
// * actions history (logs, history, recently used files, …)
// * current state of the application that can be reused on a restart (view, layout, open files, undo history, …)
// Note: This function ensures that the returned directory exists and panics if directory creation fails.
pub fn state_dir() string {
	return xdg_home_folder('XDG_STATE_HOME', '.local/state')
}

// local_bin_dir returns `$HOME/.local/bin`, which is *guaranteed* to be in the PATH of the current user.
// It is compatible with stributions, following the XDG spec from https://specifications.freedesktop.org/basedir-spec/latest/ :
// > User-specific executable files may be stored in `$HOME/.local/bin`.
// > Distributions should ensure this directory shows up in the UNIX $PATH environment variable, at an appropriate place.
// Note: This function ensures that the returned directory exists and panics if directory creation fails.
pub fn local_bin_dir() string {
	return xdg_home_folder('LOCAL_BIN_DIR', '.local/bin') // provides a way to test by setting an env variable
}

// temp_dir returns the path to a folder, that is suitable for storing temporary files.
pub fn temp_dir() string {
	mut path := getenv('TMPDIR')
	$if windows {
		if path == '' {
			// TODO: see Qt's implementation?
			// https://doc.qt.io/qt-5/qdir.html#tempPath
			// https://github.com/qt/qtbase/blob/e164d61ca8263fc4b46fdd916e1ea77c7dd2b735/src/corelib/io/qfilesystemengine_win.cpp#L1275
			path = getenv('TEMP')
			if path == '' {
				path = getenv('TMP')
			}
			if path == '' {
				path = 'C:/tmp'
			}
		}
		long_path := get_long_path(path) or { path.clone() }
		// Both are copies, so the old path has no other user.
		unsafe { path.free() }
		path = long_path
	}
	$if macos {
		// avoid /var/folders/6j/cmsk8gd90pd.... on macs
		return '/tmp'
	}
	$if android {
		// TODO: test+use '/data/local/tmp' on Android before using cache_dir()
		if path == '' {
			path = cache_dir()
		}
	}
	$if termux {
		path = '/data/data/com.termux/files/usr/tmp'
	}
	if path == '' {
		path = '/tmp'
	}
	return path
}

fn vtmp_from_shared_temp(uid int) !string {
	tmp := temp_dir()
	name := 'v_${uid}'
	vtmp := join_path_single(tmp, name)
	// Without a GC nothing else releases the parts of the joined path.
	unsafe {
		tmp.free()
		name.free()
	}
	create_folder_when_it_does_not_exist(vtmp)!
	check_private_vtmp_dir(vtmp)!
	return vtmp
}

// vtmp_dir_checked is vtmp_dir returning an error instead of panicking when the
// temporary directory is missing, a symbolic link, or owned by another user.
fn vtmp_dir_checked() !string {
	mut vtmp := getenv('VTMP')
	if vtmp.len > 0 {
		create_folder_when_it_does_not_exist(vtmp)!
		return vtmp
	}
	uid := getuid()
	$if !windows {
		cache := vtmp_cache_path(uid)
		if cache != '' {
			// A read-only home or cache must not prevent compilation.
			mkdir_all(cache, mode: 0o700) or {}
			if is_dir(cache) && is_writable(cache) {
				check_private_vtmp_dir(cache) or {
					// This temporary path was not returned.
					unsafe { cache.free() }
					return vtmp_from_shared_temp(uid)
				}
				setenv('VTMP', cache, true)
				return cache
			}
			// This temporary path was not returned.
			unsafe { cache.free() }
		}
	}
	vtmp = vtmp_from_shared_temp(uid)!
	setenv('VTMP', vtmp, true)
	return vtmp
}

// vtmp_dir returns the path to a folder, that is writable to V programs, *and* specific to the OS user.
// Set `VTMP` to override cache and temporary directory defaults.
// Existing directories must not be symbolic links, and on Unix must be owned by
// the current user with no group/other access.
// Note: This function ensures that the returned directory exists and panics if directory creation fails.
pub fn vtmp_dir() string {
	return vtmp_dir_checked() or { panic(err.msg()) }
}

fn vtmp_cache_path(uid int) string {
	xdg := getenv('XDG_CACHE_HOME')
	// The path returned by join_path_single owns a separate buffer.
	defer { unsafe { xdg.free() } }
	if is_abs_path(xdg) {
		return join_path_single(xdg, 'v/tmp')
	}
	if uid == 0 {
		return '/var/cache/v/tmp'
	}
	home := home_dir()
	defer { unsafe { home.free() } }
	if is_abs_path(home) && is_dir(home) {
		return join_path_single(home, '.cache/v/tmp')
	}
	return ''
}

fn default_vmodules_path() string {
	$if !windows {
		if getuid() == 0 {
			// root's HOME is /root; keep modules out of it
			return '/var/lib/v/vmodules'
		}
	}
	hdir := home_dir()
	if hdir != '' && is_dir(hdir) {
		return join_path_single(hdir, '.vmodules')
	}
	// In some hermetic CI/sandbox environments HOME/USERPROFILE is intentionally
	// missing. Fall back to a writable user-specific temp path.
	return join_path_single(vtmp_dir(), '.vmodules')
}

// vmodules_dir returns the first module path, honoring VMODULES before platform defaults.
pub fn vmodules_dir() string {
	paths := vmodules_paths()
	if paths.len > 0 {
		return paths[0]
	}
	return default_vmodules_path()
}

// vmodules_paths returns a list of paths, where v looks up for modules.
// You can customize it through setting the environment variable `VMODULES`.
pub fn vmodules_paths() []string {
	mut path := getenv('VMODULES')
	if path == '' {
		// unsafe { path.free() }
		path = default_vmodules_path()
	}
	defer {
		// unsafe { path.free() }
	}
	splitted := path.split(path_delimiter)
	defer {
		// unsafe { splitted.free() }
	}
	mut list := []string{cap: splitted.len}
	for i in 0 .. splitted.len {
		si := splitted[i]
		trimmed := si.trim_right(path_separator)
		list << trimmed
		// unsafe { trimmed.free() }
		// unsafe { si.free() }
	}
	return list
}

// resource_abs_path returns an absolute path, for the given `path`.
// (the path is expected to be relative to the executable program)
// See https://discordapp.com/channels/592103645835821068/592294828432424960/630806741373943808
// It gives a convenient way to access program resources like images, fonts, sounds and so on,
// *no matter* how the program was started, and what is the current working directory.
@[manualfree]
pub fn resource_abs_path(path string) string {
	exe := executable()
	dexe := dir(exe)
	mut base_path := real_path(dexe)
	vresource := getenv('V_RESOURCE_PATH')
	if vresource.len != 0 {
		// base_path takes ownership of vresource, and is freed below.
		unsafe { base_path.free() }
		base_path = vresource
	} else {
		unsafe { vresource.free() }
	}
	fp := join_path_single(base_path, path)
	res := real_path(fp)
	unsafe {
		fp.free()
		base_path.free()
		dexe.free()
		exe.free()
	}
	return res
}

pub struct Uname {
pub mut:
	sysname  string
	nodename string
	release  string
	version  string
	machine  string
}

// execute_or_panic returns the os.Result of executing `cmd`, or panic with its output on failure.
@[deprecated: 'use os.exec_or_panic with an argument array; command strings can allow shell injection']
pub fn execute_or_panic(cmd string) Result {
	res := execute_shell(cmd)
	if res.exit_code != 0 {
		eprintln('failed    cmd: ${cmd}')
		eprintln('failed   code: ${res.exit_code}')
		panic(res.output)
	}
	return res
}

// execute_or_exit returns the os.Result of executing `cmd`, or exit with its output on failure.
@[deprecated: 'use os.exec_or_exit with an argument array; command strings can allow shell injection']
pub fn execute_or_exit(cmd string) Result {
	res := execute_shell(cmd)
	if res.exit_code != 0 {
		eprintln('failed    cmd: ${cmd}')
		eprintln('failed   code: ${res.exit_code}')
		eprintln(res.output)
		exit(1)
	}
	return res
}

// execute_opt returns the os.Result of executing `cmd`, or an error with its output on failure.
@[deprecated: 'use os.exec_opt with an argument array; command strings can allow shell injection']
pub fn execute_opt(cmd string) !Result {
	res := execute_shell(cmd)
	if res.exit_code != 0 {
		return error(res.output)
	}
	return res
}

// exec_or_panic returns the os.Result of executing `args`, or panic with its output on failure.
pub fn exec_or_panic(args []string) Result {
	res := exec(args)
	if res.exit_code != 0 {
		eprintln('failed    cmd: ${args}')
		eprintln('failed   code: ${res.exit_code}')
		panic(res.output)
	}
	return res
}

// exec_or_exit returns the os.Result of executing `args`, or exit with its output on failure.
pub fn exec_or_exit(args []string) Result {
	res := exec(args)
	if res.exit_code != 0 {
		eprintln('failed    cmd: ${args}')
		eprintln('failed   code: ${res.exit_code}')
		eprintln(res.output)
		exit(1)
	}
	return res
}

// exec_opt returns the os.Result of executing `args`, or an error with its output on failure.
pub fn exec_opt(args []string) !Result {
	res := exec(args)
	if res.exit_code != 0 {
		return error(res.output)
	}
	return res
}

// quoted path - return a quoted version of the path, depending on the platform.
pub fn quoted_path(path string) string {
	$if windows {
		return if path.ends_with(path_separator) {
			'"${path + path_separator}"'
		} else {
			'"${path}"'
		}
	} $else {
		return "'" + path.replace("'", "'\\''") + "'"
	}
}

// config_dir returns the path to the user configuration directory (depending on the platform).
// On Windows, that is `%AppData%`.
// On macOS, that is `~/Library/Application Support`.
// On the rest, that is `$XDG_CONFIG_HOME`, or if that is not available, `~/.config`.
// If the path cannot be determined, it returns an error.
// (for example, when `$HOME` on Linux, or `%AppData%` on Windows is not defined)
pub fn config_dir() !string {
	$if windows {
		app_data := getenv('AppData')
		if app_data != '' {
			return app_data
		}
	} $else $if macos || darwin || ios {
		home := home_dir()
		if home != '' {
			return home + '/Library/Application Support'
		}
	} $else {
		xdg_home := getenv('XDG_CONFIG_HOME')
		if xdg_home != '' {
			return xdg_home
		}
		home := home_dir()
		if home != '' {
			return home + '/.config'
		}
	}
	return error('Cannot find config directory')
}

// Stat struct modeled on POSIX.
pub struct Stat {
pub:
	dev   u64 // ID of device containing file
	inode u64 // Inode number
	mode  u32 // File type and user/group/world permission bits
	nlink u64 // Number of hard links to file
	uid   u32 // Owner user ID
	gid   u32 // Owner group ID
	rdev  u64 // Device ID (if special file)
	size  u64 // Total size in bytes
	atime i64 // Last access (seconds since UNIX epoch)
	mtime i64 // Last modified (seconds since UNIX epoch)
	ctime i64 // Last status change (seconds since UNIX epoch)
}
