module os

// short_path is a Windows-only helper that returns the DOS 8.3 short path.
// On non-Windows platforms it simply returns the given path unchanged,
// so that callers guarded by `$if windows { ... }` type-check on other targets.
pub fn short_path(path string) string {
	return path
}

// path_separator is the platform specific separator string, used between the folders and filenames in a path. It is '/' on POSIX, and '\\' on Windows.
pub const path_separator = '/'

// path_delimiter is the platform specific delimiter string, used between the paths in environment variables like PATH. It is ':' on POSIX, and ';' on Windows.
pub const path_delimiter = ':'

// path_devnull is a platform-specific file path of the null device.
// It is '/dev/null' on POSIX, and r'\\.\nul' on Windows.
pub const path_devnull = '/dev/null'

const executable_suffixes = ['']

const stdin_value = 0
const stdout_value = 1
const stderr_value = 2

// (Must be realized in Syscall) (Must be specified)
// ref: http://www.ccfit.nsu.ru/~deviv/courses/unix/unix/ng7c229.html
pub const s_ifmt = u32(0xF000) // type of file
pub const s_ifsock = u32(0xC000) // socket
pub const s_iflnk = u32(0xa000) // link
pub const s_ifreg = u32(0x8000) // regular file
pub const s_ifblk = u32(0x6000) // block device
pub const s_ifdir = u32(0x4000) // directory
pub const s_ifchr = u32(0x2000) // character device
pub const s_ififo = u32(0x1000) // FIFO
pub const s_isuid = u32(0o4000) // SUID
pub const s_isgid = u32(0o2000) // SGID
pub const s_isvtx = u32(0o1000) // Sticky
pub const s_irusr = u32(0o0400) // Read by owner
pub const s_iwusr = u32(0o0200) // Write by owner
pub const s_ixusr = u32(0o0100) // Execute by owner
pub const s_irgrp = u32(0o0040) // Read by group
pub const s_iwgrp = u32(0o0020) // Write by group
pub const s_ixgrp = u32(0o0010) // Execute by group
pub const s_iroth = u32(0o0004) // Read by others
pub const s_iwoth = u32(0o0002) // Write by others
pub const s_ixoth = u32(0o0001)

@[noescape: 'path']
fn C.utime(path &char, times &C.utimbuf) i32

fn C.uname(name &C.utsname) i32

@[noescape: 'target, link_name']
fn C.symlink(target &char, link_name &char) i32

fn C.readlink(&char, &char, uint) i32

@[noescape: 'origin, target']
fn C.link(origin &char, target &char) i32

fn C.gethostname(&char, uint) i32

// Note: not available on Android fn C.getlogin_r(&char, int) int
fn C.getlogin() &char

fn C.getppid() i32

fn C.getgid() i32

fn C.getegid() i32

fn C.v_os_execute_capture_start(cmd &char, child_pid &i32, read_fd &i32) i32

fn C.v_os_exec_capture_start(argv &&char, child_pid &i32, read_fd &i32) i32

enum GlobMatch {
	exact
	ends_with
	starts_with
	start_and_ends_with
	contains
	any
}

fn glob_match_wildcard(name string, pattern string) bool {
	parts := pattern.split('*')
	if !name.starts_with(parts[0]) {
		return false
	}
	mut pos := parts[0].len
	for i in 1 .. parts.len {
		part := parts[i]
		if part == '' {
			continue
		}
		if i == parts.len - 1 {
			return name.ends_with(part) && name.len - part.len >= pos
		}
		offset := name[pos..].index(part) or { return false }
		pos += offset + part.len
	}
	return true
}

fn glob_match(dir string, pattern string, next_pattern string, is_last bool, after_double_star bool, mut matches []string) []string {
	mut subdirs := []string{}
	if is_file(dir) {
		return subdirs
	}
	mut files := ls(dir) or { return subdirs }
	mut mode := GlobMatch.exact
	mut pat := pattern
	if pat == '*' {
		mode = GlobMatch.any
		if !is_last && next_pattern != '' && !after_double_star {
			for file in files {
				if is_dir('${dir}/${file}') {
					subdirs << '${dir}/${file}'
				}
			}
			return subdirs
		}
	}
	if pat == '**' {
		files = walk_ext(dir, '')
		pat = next_pattern
	}
	if pat.starts_with('*') {
		mode = .ends_with
		pat = pat[1..]
	}
	if pat.ends_with('*') {
		mode = if mode == .ends_with { GlobMatch.contains } else { GlobMatch.starts_with }
		pat = pat[..pat.len - 1]
	}
	if pat.contains('*') {
		mode = .start_and_ends_with
	}
	for file in files {
		mut fpath := file
		f := if file.contains(path_separator) {
			pathwalk := file.split(path_separator)
			pathwalk[pathwalk.len - 1]
		} else {
			fpath = if dir == '.' { file } else { '${dir}/${file}' }
			file
		}
		if f in ['.', '..'] || f == '' || (after_double_star && f.starts_with('.')) {
			continue
		}
		hit := match mode {
			.any {
				true
			}
			.exact {
				f == pat
			}
			.starts_with {
				f.starts_with(pat)
			}
			.ends_with {
				f.ends_with(pat)
			}
			.start_and_ends_with {
				// Keep the original edge wildcards and match every interior piece in order.
				glob_match_wildcard(f, if pattern == '**' { next_pattern } else { pattern })
			}
			.contains {
				f.contains(pat)
			}
		}

		if hit {
			if is_dir(fpath) {
				if after_double_star && !is_last && is_link(fpath) {
					continue
				}
				subdirs << fpath
				if is_last {
					matches << '${fpath}${path_separator}'
				}
			} else if is_last {
				matches << fpath
			}
		}
	}
	return subdirs
}

fn glob_subdirs(dir string) []string {
	mut dirs := [dir]
	mut stack := [dir]
	for stack.len > 0 {
		current := stack.pop()
		for entry in ls(current) or { continue } {
			if entry == '' || entry.starts_with('.') {
				continue
			}
			path := if current == '.' { entry } else { '${current}/${entry}' }
			if is_dir(path) && !is_link(path) {
				dirs << path
				stack << path
			}
		}
	}
	return dirs
}

fn native_glob_pattern(pattern string, mut matches []string) ! {
	steps := pattern.split(path_separator)
	mut cwd := if pattern.starts_with(path_separator) { path_separator } else { '.' }
	// A leading `.` or `..` says where the search starts; it is not a pattern to
	// match the entries of a folder against. It is folded into the start folder,
	// and put back in front of the results verbatim, the way `glob(3)` reports
	// them: `./a/*.v` yields `./a/x.v`, not `a/x.v`.
	mut first := 0
	mut prefix := ''
	for first + 1 < steps.len && (steps[first] == '.' || steps[first] == '..') {
		prefix += '${steps[first]}${path_separator}'
		cwd = if cwd == '.' { steps[first] } else { '${cwd}/${steps[first]}' }
		first++
	}
	from := matches.len
	mut subdirs := [cwd]
	for i := first; i < steps.len; i++ {
		step := steps[i]
		is_last := i + 1 == steps.len
		step2 := if is_last { step } else { steps[i + 1] }
		if step == '' {
			continue
		}
		if step == '.' || step == '..' {
			mut next := []string{}
			for sd in subdirs {
				next << if sd == '.' { step } else { '${sd}/${step}' }
			}
			subdirs = next.clone()
			continue
		}
		if step == '**' && !is_last {
			mut next := []string{}
			for sd in subdirs {
				for dir in glob_subdirs(sd) {
					if dir !in next {
						next << dir
					}
				}
			}
			subdirs = next.clone()
			continue
		}
		// The segment matched in each walked directory shares walk_ext's entry rules.
		after_double_star := i > first && steps[i - 1] == '**'
		mut subs := []string{}
		for sd in subdirs {
			// The folders walked already carry the start folder in front.
			subs << glob_match(sd.replace('//', '/'), step, step2, is_last, after_double_star, mut matches)
		}
		subdirs = subs.clone()
	}
	if prefix != '' {
		// The walk reports paths rooted at the folded start folder; swap that
		// root for the prefix as it was written in the pattern. From `.`, only the
		// folders matched by a wildcard or walked by `**` start with `./`.
		walked := '${cwd}${path_separator}'
		for i := from; i < matches.len; i++ {
			found := matches[i]
			matches[i] = if found.starts_with(walked) {
				'${prefix}${found[walked.len..]}'
			} else {
				'${prefix}${found}'
			}
		}
	}
}

// utime changes the access and modification times of the inode specified by path.
// It returns POSIX error message, if it can not do so.
pub fn utime(path string, actime i64, modtime i64) ! {
	u := C.utimbuf{actime, modtime}
	if C.utime(&char(path.str), &u) != 0 {
		return error_with_code(posix_get_error_msg(C.errno), C.errno)
	}
}

$if linux {
	// vlibc_utsname_field copies a fixed-size, NUL-padded kernel utsname field.
	fn vlibc_utsname_field(field [65]u8) string {
		mut end := field.len
		for i, b in field {
			if b == 0 {
				end = i
				break
			}
		}
		return field[..end].bytestr()
	}
}

// uname returns information about the platform on which the program is running.
// For example:
// ```v ignore
// os.Uname{
//     sysname: 'Linux'
//     nodename: 'nemesis'
//     release: '5.15.0-57-generic'
//     version: '#63~20.04.1-Ubuntu SMP Wed Nov 30 13:40:16 UTC 2022'
//     machine: 'x86_64'
// }
// ```
// where the fields have the following meaning:
// - `sysname` is the name of this implementation of the operating system
// - `nodename` is the name of this node within an implementation-dependent communications network
// - `release` is the current release level of this implementation
// - `version` is the current version level of this release
// - `machine` is the name of the hardware type, on which the system is running
//
// See also https://pubs.opengroup.org/onlinepubs/7908799/xsh/sysutsname.h.html
pub fn uname() Uname {
	mut u := Uname{}
	$if freestanding || syscalls {
		// the linux utsname layout: six NUL-gapped 65-byte fields; every
		// field string clones out of the buffer before it is freed
		d := unsafe { malloc_noscan(6 * 65) }
		rc := bf_uname(&u8(d))
		if rc == 0 {
			unsafe {
				u.sysname = (&u8(d)).vstring().clone()
				u.nodename = (&u8(d + 65)).vstring().clone()
				u.release = (&u8(d + 130)).vstring().clone()
				u.version = (&u8(d + 195)).vstring().clone()
				u.machine = (&u8(d + 260)).vstring().clone()
			}
		}
		unsafe { free(d) }
	} $else {
		// `$else` keeps libc's uname out of freestanding builds: on FreeBSD the
		// C preamble's inline uname calls libc's __xuname
		$if vlibc ? {
			vu := vlibc_uname()
			$if linux {
				// Linux exposes the kernel's fixed-size utsname fields.
				u.sysname = vlibc_utsname_field(vu.sysname)
				u.nodename = vlibc_utsname_field(vu.nodename)
				u.release = vlibc_utsname_field(vu.release)
				u.version = vlibc_utsname_field(vu.version)
				u.machine = vlibc_utsname_field(vu.machine)
			} $else {
				u.sysname = vu.sysname
				u.nodename = vu.nodename
				u.release = vu.release
				u.version = vu.version
				u.machine = vu.machine
			}
		} $else {
			unsafe {
				d := &C.utsname(malloc_noscan(int(sizeof(C.utsname))))
				// illumos returns 1 on success (SysV heritage), Linux and the BSDs
				// return 0, and both return -1 on error, so anything non-negative
				// means the struct is filled.
				if C.uname(d) >= 0 {
					u.sysname = cstring_to_vstring(d.sysname)
					u.nodename = cstring_to_vstring(d.nodename)
					u.release = cstring_to_vstring(d.release)
					u.version = cstring_to_vstring(d.version)
					u.machine = cstring_to_vstring(d.machine)
				}
				free(d)
			}
		}
	}
	return u
}

// hostname returns the hostname (system's DNS name) or POSIX error message if the hostname call fails.
pub fn hostname() !string {
	$if freestanding || syscalls {
		name := uname().nodename
		if name.len == 0 {
			return error('os.hostname: uname did not report a node name')
		}
		return name
	}
	$if vlibc ? {
		name := uname().nodename
		if name.len == 0 {
			return error('os.hostname: uname did not report a node name')
		}
		return name
	}
	mut hstnme := ''
	size := 256
	buf := unsafe { &char(malloc_noscan(size)) }
	if C.gethostname(buf, size) == 0 {
		hstnme = unsafe { cstring_to_vstring(buf) }
		unsafe { free(buf) }
		return hstnme
	}
	return error(posix_get_error_msg(C.errno))
}

// loginname returns the name of the user logged in on the controlling terminal of the process.
// It returns a POSIX error message, if the getlogin call fails.
pub fn loginname() !string {
	x := C.getlogin()
	if !isnil(x) {
		return unsafe { cstring_to_vstring(x) }
	}
	return error(posix_get_error_msg(C.errno))
}

// ls returns ![]string of the files and dirs in the given `path` ( os.ls uses C.readdir ). Symbolic links are returned to be files. For recursive list see os.walk functions.
// The entries come in the order the operating system reports them, which os.ls does not sort.
// That order differs between platforms and filesystems, so call `.sort()` on the result when
// a stable order is needed.
// See also: `os.walk`, `os.walk_ext`, `os.is_dir`, `os.is_file`
// Example:
// ```
//   entries := os.ls(os.home_dir()) or { [] }
//   for entry in entries {
//     if os.is_dir(os.join_path(os.home_dir(), entry)) {
//       println('dir: ${entry}')
//     } else {
//       println('file: ${entry}')
//     }
//   }
// ```
@[manualfree]
pub fn ls(path string) ![]string {
	if path == '' {
		return error('ls() expects a folder, not an empty string')
	}
	$if vlibc ? {
		names, e := vlibc_list_dir(path)
		if e != .enoerror {
			code := int(e)
			return error_with_code('ls() couldnt open dir "${path}": ' + posix_get_error_msg(code),
				code)
		}
		return names
	}
	$if freestanding || syscalls {
		return fsys_ls(path)
	}
	$if !freestanding && !syscalls {
		dir_ptr := unsafe { C.opendir(&char(path.str)) }
		if isnil(dir_ptr) {
			return error_posix(msg: 'ls() couldnt open dir "${path}"')
		}
		mut res := []string{cap: 50}
		// Free each outgrown buffer: `res` is only appended to until it is returned.
		unsafe { res.flags.set(.noslices) }
		mut ent := &C.dirent(unsafe { nil })
		for {
			ent = C.readdir(dir_ptr)
			if isnil(ent) {
				break
			}
			unsafe {
				bptr := &u8(&ent.d_name[0])
				// vfmt off
			if bptr[0] == 0 || (bptr[0] == `.` && bptr[1] == 0) || (bptr[0] == `.` && bptr[1] == `.` && bptr[2] == 0) {
				continue
			}
			res << tos_clone(bptr)
			// vfmt on
		}
	}
		C.closedir(dir_ptr)
		// The caller may slice `res`, so it has to keep outgrown buffers again.
		unsafe { res.flags.clear(.noslices) }
		return res
	}
}

// mkdir creates a new directory with the specified path.
pub fn mkdir(path string, params MkdirParams) ! {
	if path == '.' {
		return
	}
	apath := real_path(path)
	$if vlibc ? {
		e := vlibc_mkdir(apath, u32(params.mode))
		if e != .enoerror {
			code := int(e)
			return error_with_code('mkdir "${path}": ' + posix_get_error_msg(code), code)
		}
		return
	}
	$if freestanding || syscalls {
		e := bf_mkdir(apath, u64(params.mode))
		if e != 0 {
			return error_with_code('mkdir: ' + fsys_errno_message(e), e)
		}
		return
	}
	$if !freestanding && !syscalls {
		r := unsafe { C.mkdir(&char(apath.str), params.mode) }
		if r == -1 {
			return error_posix()
		}
	}
}

// execute starts the specified command, waits for it to complete, and returns its output.
// It blocks without a timeout on fd_slurp and C.waitpid until the child closes
// its output and exits; use util.exec_with_timeout for a bounded wait.
@[deprecated: 'use os.exec with an argument array; command strings can allow shell injection']
pub fn execute(cmd string) Result {
	return execute_shell(cmd)
}

fn execute_shell(cmd string) Result {
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		return fsys_execute_shell(cmd)
	} $else $if freestanding || syscalls {
		return Result{ exit_code: -1, output: 'exec("${cmd}") is not supported in freestanding builds' }
	} $else {
		// The C capture helper writes C int values, including on big-endian hosts.
		mut pid := i32(0)
		mut read_fd := i32(-1)
		v_os_execute_lock()
		rc := C.v_os_execute_capture_start(&char(cmd.str), &pid, &read_fd)
		v_os_execute_unlock()
		if rc != 0 {
			return Result{
				exit_code: -1
				output:    'exec("${cmd}") failed'
			}
		}
		soutput := fd_slurp_string(int(read_fd))
		fd_close(int(read_fd))
		mut status := i32(0)
		for {
			C.errno = 0
			if C.waitpid(pid, &status, 0) != -1 {
				break
			}
			if C.errno == C.EINTR {
				continue
			}
			return Result{
				exit_code: -1
				output:    soutput
			}
		}
		exit_code, _ := posix_wait4_to_exit_status(int(status))
		return Result{
			exit_code: exit_code
			output:    soutput
		}
	}
}

// exec starts the specified command with arguments, waits for it to complete, and returns its output.
// It blocks without a timeout on fd_slurp and C.waitpid until the child closes
// its output and exits; use util.exec_with_timeout for a bounded wait.
pub fn exec(args []string) Result {
	if args.len == 0 {
		return Result{
			exit_code: -1
			output:    'exec requires at least one argument'
		}
	}
	$if (freestanding || syscalls) && !native && ((linux && (amd64 || arm64)) || (macos && amd64)) {
		return fsys_exec_capture(args, args[0])
	} $else $if freestanding || syscalls {
		return Result{ exit_code: -1, output: 'exec("${args[0]}") is not supported in freestanding builds' }
	} $else {
		mut cargs := []&char{cap: args.len + 1}
		// Borrow argv entries until the native capture helper consumes them.
		for i in 0 .. args.len { cargs << &char(args[i].str) }
		cargs << &char(unsafe { nil })
		// The C capture helper writes C int values, including on big-endian hosts.
		mut pid := i32(0)
		mut read_fd := i32(-1)
		v_os_execute_lock()
		rc := C.v_os_exec_capture_start(cargs.data, &pid, &read_fd)
		v_os_execute_unlock()
		if rc != 0 {
			return Result{
				exit_code: -1
				output:    'exec("${args[0]}") failed'
			}
		}
		soutput := fd_slurp_string(int(read_fd))
		fd_close(int(read_fd))
		mut status := i32(0)
		for {
			C.errno = 0
			if C.waitpid(pid, &status, 0) != -1 {
				break
			}
			if C.errno == C.EINTR {
				continue
			}
			return Result{
				exit_code: -1
				output:    soutput
			}
		}
		exit_code, _ := posix_wait4_to_exit_status(int(status))
		return Result{
			exit_code: exit_code
			output:    soutput
		}
	}
}

// raw_execute does the same as `execute` on Unix platforms.
// On Windows raw_execute starts the specified command, waits for it to complete, and returns its output.
// It blocks without a timeout on the child's output and exit status; prefer
// exec_opt or os.util.exec_with_timeout.
// It's marked as `unsafe` to help emphasize the problems that may arise by allowing, for example,
// user provided escape sequences.
@[deprecated: 'use os.exec with an argument array; command strings can allow shell injection']
@[unsafe]
pub fn raw_execute(cmd string) Result {
	return execute_shell(cmd)
}

// symlink creates a symbolic link named link_name, which points to target.
// It returns a POSIX error message, if it can not do so.
pub fn symlink(target string, link_name string) ! {
	$if vlibc ? {
		e := vlibc_symlink(target, link_name)
		if e != .enoerror {
			return error_with_code(posix_get_error_msg(int(e)), int(e))
		}
		return
	}
	res := C.symlink(&char(target.str), &char(link_name.str))
	if res == 0 {
		return
	}
	return error(posix_get_error_msg(C.errno))
}

// readlink reads the target of a symbolic link.
// It returns a POSIX error message if it can not do so.
//
// Note that the target of a symbolic link can be any string:
// it is often used to point to another path, but the target is not guaranteed
// to resolve as a path, nor to point to a path that exists.
@[manualfree]
pub fn readlink(path string) !string {
	$if freestanding || syscalls {
		mut d := [4096]u8{}
		nr, e := bf_readlink(path, &d[0], d.len)
		if e != 0 {
			return error_with_code(fsys_errno_message(e), e)
		}
		return unsafe { (&d[0]).vstring_with_len(nr) }.clone()
	}
	$if vlibc ? {
		mut d := [max_path_buffer_size]u8{}
		nr, e := vlibc_readlink(path, &d[0], d.len)
		if e != .enoerror {
			return error_with_code(posix_get_error_msg(int(e)), int(e))
		}
		return unsafe { (&d[0]).vstring_with_len(nr).clone() }
	}
	// Use a region of stack to get information into; we'll return new memory of more precise size later.
	mut buf := [max_path_buffer_size]u8{}
	// readlink returns the number of bytes written into buf, or -1 for errors.
	res := C.readlink(&char(path.str), &char(&buf[0]), max_path_buffer_size)
	if res < 0 {
		return last_error()
	}
	// Common case: we got a complete read into our buffer on the stack.
	// In this case, copy the data into a new heap-allocated string that's right-sized
	// (we can't return memory from our stack).
	if res < max_path_buffer_size {
		return unsafe { (&buf[0]).vstring_with_len(res).clone() }
	}
	// If the number of bytes read wasn't less than as many as we said we'd accept: that means we might not have gotten a complete read.
	// In this case, we have to start doing heap allocations, increasingly large, and simply check until we get a complete one.
	// Whenever we do succeed: we'll return a string that refers to a subset of that possibly excessively sized buffer,
	// because we're already on the heap and returning it is valid; and because allocating a new buffer just
	// to save some resident memory is usually a poor trade of spending of time just to reclaim a very minor amount of space.
	mut size := max_path_buffer_size
	for {
		size *= 2
		mut buf2 := unsafe { &char(malloc_noscan(size)) }
		res2 := C.readlink(&char(path.str), buf2, size)
		if res2 < 0 {
			return last_error()
		}
		if res2 < size {
			unsafe {
				buf2[res2] = 0
				return cstring_to_vstring(buf2)
			}
		}
		unsafe { free(buf2) } // and then loop around to try again with a larger one.
	}
	return error('${@METHOD} unreachable code')
}

// link creates a new link (also known as a hard link) to an existing file.
// It returns a POSIX error message, if it can not do so.
pub fn link(origin string, target string) ! {
	res := C.link(&char(origin.str), &char(target.str))
	if res == 0 {
		return
	}
	return error(posix_get_error_msg(C.errno))
}

// get_error_msg return error code representation in string.
pub fn get_error_msg(code int) string {
	return posix_get_error_msg(code)
}

pub fn (mut f File) close() {
	$if freestanding || syscalls {
		if !f.is_opened {
			return
		}
		f.is_opened = false
		bf_close(f.fd)
		return
	}
	$if !freestanding && !syscalls {
		if !f.is_opened {
			return
		}
		f.is_opened = false
		cfile := f.cfile
		f.cfile = unsafe { nil }
		C.fflush(cfile)
		C.fclose(cfile)
	}
}

fn C.mkstemp(stemplate &u8) i32

// ensure_folder_is_writable checks that `folder` exists, and is writable to the process
// by creating an empty file in it, then deleting it.
@[manualfree]
pub fn ensure_folder_is_writable(folder string) ! {
	if !exists(folder) {
		return error_with_code('`${folder}` does not exist', 1)
	}
	if !is_dir(folder) {
		return error_with_code('`${folder}` is not a folder', 2)
	}
	tmp_perm_check := join_path_single(folder, 'XXXXXX')
	defer {
		unsafe { tmp_perm_check.free() }
	}
	unsafe {
		x := C.mkstemp(&char(tmp_perm_check.str))
		if -1 == x {
			return error_with_code('folder `${folder}` is not writable', 3)
		}
		C.close(x)
	}
	rm(tmp_perm_check)!
}

// getpid returns the process ID (PID) of the calling process.
@[inline]
pub fn getpid() int {
	$if freestanding || syscalls {
		return bf_getpid()
	}
	$if !freestanding && !syscalls {
		$if vlibc ?&& !i386 {
			return int(vlibc_sys_getpid())
		}
		return C.getpid()
	}
}

// getppid returns the process ID of the parent of the calling process.
@[inline]
pub fn getppid() int {
	$if freestanding || syscalls {
		return bf_getppid()
	}
	$if vlibc ?&& !i386 {
		return int(vlibc_sys_getppid())
	}
	return C.getppid()
}

// getuid returns the real user ID of the calling process.
@[inline]
pub fn getuid() int {
	$if vlibc ?&& !i386 {
		return int(vlibc_sys_getuid())
	}
	return C.getuid()
}

// geteuid returns the effective user ID of the calling process.
@[inline]
pub fn geteuid() int {
	$if vlibc ?&& !i386 {
		return int(vlibc_sys_geteuid())
	}
	return C.geteuid()
}

// getgid returns the real group ID of the calling process.
@[inline]
pub fn getgid() int {
	$if vlibc ?&& !i386 {
		return int(vlibc_sys_getgid())
	}
	return C.getgid()
}

// getegid returns the effective group ID of the calling process.
@[inline]
pub fn getegid() int {
	$if vlibc ?&& !i386 {
		return int(vlibc_sys_getegid())
	}
	return C.getegid()
}

// Turns the given bit on or off, depending on the `enable` parameter.
pub fn posix_set_permission_bit(path_s string, mode u32, enable bool) {
	mut new_mode := u32(0)
	if s := stat(path_s) {
		new_mode = s.mode
	}
	match enable {
		true { new_mode |= mode }
		false { new_mode &= (0o7777 - mode) }
	}

	C.chmod(&char(path_s.str), int(new_mode))
}

// get_long_path has no meaning for *nix, but has for windows, where `c:\folder\some~1` for example
// can be the equivalent of `c:\folder\some spa ces`. On *nix, it just returns a copy of the input path.
fn get_long_path(path string) !string {
	return path.clone()
}

fn C.sysconf(name i32) i64

// page_size returns the page size in bytes.
pub fn page_size() int {
	$if freestanding || syscalls {
		// there is no auxv walker to run getauxval(AT_PAGESZ); 4096 is the
		// kernel default on the supported architectures
		return 4096
	}
	return int(C.sysconf(C._SC_PAGESIZE))
}

struct C.statvfs {
	f_bsize  uint
	f_frsize uint
	f_blocks uint
	f_bfree  uint
	f_bavail uint
}

// disk_usage returns disk usage of `path`.
@[manualfree]
pub fn disk_usage(path string) !DiskUsage {
	mpath := if path == '' { '.' } else { path }
	defer { unsafe { mpath.free() } }
	mut vfs := C.statvfs{}
	ret := unsafe { C.statvfs(&char(mpath.str), &vfs) }
	if ret == -1 {
		return error('cannot get disk usage of path')
	}
	// f_blocks counts f_frsize units (POSIX). f_bsize is the preferred I/O size,
	// which Solaris and FreeBSD report far above the fragment size, so using it
	// overstated the disk size.
	mut unit := u64(vfs.f_frsize)
	if unit == 0 {
		unit = u64(vfs.f_bsize)
	}
	f_blocks := u64(vfs.f_blocks)
	f_bavail := u64(vfs.f_bavail)
	f_bfree := u64(vfs.f_bfree)
	return DiskUsage{
		total:     unit * f_blocks
		available: unit * f_bavail
		used:      unit * (f_blocks - f_bfree)
	}
}
