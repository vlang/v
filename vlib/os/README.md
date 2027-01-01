## Description

`os` provides common OS/platform independent functions for accessing
command line arguments, reading/writing files, listing folders,
handling processes etc.

`os.vtmp_dir()` honors `VTMP` first. Unix builds prefer an absolute `XDG_CACHE_HOME`
with `v/tmp` appended. Otherwise they try `~/.cache/v/tmp` for an existing home or
`/var/cache/v/tmp` for root. Windows and systems without a usable cache use
`v_<uid>` under `os.temp_dir()`.

`VMODULES` overrides the global module directory. The default is `~/.vmodules` for an
existing home or `.vmodules` under `os.vtmp_dir()` otherwise. Unix root uses
`/var/lib/v/vmodules`.

See [Named pipes](fifo.md) for client/server FIFO endpoints.

On Windows, when `Process.is_alive()` detects that the child has exited, it records the
exit code in `Process.code`. Still call `wait()` to release process resources.

On Windows, `os.data_dir()` uses `%LocalAppData%` for user-specific
application data.

On macOS, `os.Signal` uses Darwin's signal numbers, including for handlers registered
with `os.signal_opt` and values passed back to a handler. The unsupported `.stkflt`,
`.poll`, and `.pwr` members have negative values; registering them returns an error.

`os.user_os()` returns `wasm32_emscripten` when compiled for Emscripten.

On Windows, `os.environ()` walks UTF-16 environment entries without losing non-ASCII names or
values. If the operating system cannot provide an environment block, it returns an empty map.

Windows process output preserves NUL delimiters in UTF-8 even when the output includes CRLF.
Output that looks like UTF-16 is still decoded automatically.

With the C backend, freestanding Linux AMD64/ARM64 and macOS AMD64 support live
`setenv`, `unsetenv`, `clearenv`, `getenv_opt` and `environ` operations without libc.
Empty inherited values remain distinct from absent variables. Updates use process-owned
storage, even inside a scoped arena; getter results and environment maps belong to the
caller's allocator and survive later updates. These syscall-only environment operations are
serialized across V threads. Ignored or unchanged updates do not allocate, and a failed
allocation leaves the old value intact. macOS ARM64 uses libSystem's environment services.

### File lifetimes

With the C backend and `-ownership`, a file returned by `os.open_file`, `os.open` or
`os.create` closes when its owner leaves scope. Assignment and return transfer ownership.
Use a reference to borrow the file. Keep the owner alive and open while using the reference
or the underlying descriptor. Calling `close()` early is safe, including before scope exit.
The streams returned by `os.stdin()`, `os.stdout()` and `os.stderr()` are borrowed and stay
open at scope exit. Without ownership checking, close files explicitly.

### Temporary files

`os.create_temp_file(dir)!` creates a new file exclusively and returns its path and open
read/write handle. Pass an empty string to use `os.temp_dir()`. The requested Unix mode
is `0600`. Close the handle and remove the file when you finish using it.

### Console input

`os.get_raw_stdin()` reads to EOF and returns all input bytes, including newlines and NUL bytes.
Use `os.get_raw_line()` to read a single line instead.

On Windows, `os.input()` supports both console and redirected standard input.
It returns an empty string when the standard input handle is invalid.

### Memory-mapped files

See [memory-mapped files](mmap.md) for file mappings and safe use of their byte views.

### File sizes

`os.truncate(path, len)` preserves the first `len` bytes when shrinking an existing file.
Extending a file preserves its contents and fills the added bytes with zeros.
Passing its current size leaves its contents unchanged; a missing file returns an error.

### Path helpers

On Unix, `os.cp_all(src, dst, overwrite)` preserves symbolic links inside a directory tree.
It copies each link's original target text, including relative paths and dangling targets.
A symbolic link passed as `src` itself is resolved before copying. Windows keeps its existing
behavior of following links during the copy.

Windows short-path expansion counts output capacity in UTF-16 characters and reports an
insufficient output buffer as an error.

`os.executable()` returns the process executable path. On Linux, NetBSD, and DragonFly,
it uses the exact byte count returned by `readlink`, without requiring a NUL terminator.
Targets without a platform-specific lookup, including Android, use `os.args[0]`, the startup
directory, and `PATH` as a best-effort fallback.

`os.base()` removes all trailing separators before returning the final path element.
For example, `os.base('a///')` returns `a`. An empty path returns `.`, and a path made
entirely of separators returns one separator (`/` for `///`, or `\` for `\\`).

`is_abs_path` follows the host operating system's path conventions. On Unix,
a leading `/` identifies an absolute path. On Windows, it accepts drive-rooted
paths (`C:/x`), UNC paths containing a server and share (`//Host/share`), and
paths rooted on the current drive (`/x` or `\x`). The last form depends on the
current drive; this predicate does not promise that the path names a drive.
A bare doubled separator (`//` or `\\`) is an incomplete UNC path and returns
false. Both slash styles, including mixed separators, are accepted on Windows.

This preserves V's rooted-path convention; it differs from Go's
`filepath.IsAbs`, which requires a fully qualified Windows path.

`os.join_path()` and `os.join_path_single()` ignore empty elements and collapse
repeated separators between elements. For example, joining `a` with `/b` gives
`a/b` on POSIX or `a\b` on Windows. An absolute first nonempty element keeps its
root: joining `''` with `/b` gives `/b` on POSIX or `\b` on Windows. Windows UNC
and device prefixes keep their initial double separator. A relative first element
such as `./b` still gives `b` when the base is empty. A component containing only
the current directory, such as `./` or `././`, remains `.` instead of an empty path.

`os.dir()` returns everything before the last separator, matching the classic
`dirname` behaviour. It is not a "go up one level" primitive: on Windows it
answers `.` for `C:` and the bare volume `C:` for `C:\dir`, and both of those
name a *current* directory rather than a location in the given path.

`os.dir()`, `os.base()`, `os.file_name()` and `os.split_path()` agree on what a
separator is. `/` always is one. `\` is one on Windows, so a path may mix both
there: `os.file_name(r'a/b\c')` is `c`. On other systems `\` is a valid file name
character, so the same call gives `b\c`; it separates only in a path that has no
`/` at all, which keeps a Windows style path such as `a\b\c.v` usable everywhere.

`os.parent_dir()` is the walking variant. Every value it returns is safe to
probe directly, and it returns an empty string once there is no parent left:

```v ignore
mut dir := os.dir(os.real_path(some_file))
for dir != '' {
    if os.is_file(os.join_path_single(dir, 'v.mod')) {
        break
    }
    dir = os.parent_dir(dir)
}
```

It differs from `os.dir()` in three ways:

- A filesystem root has no parent, so `/`, `C:\`, `C:`, `\\server\share` and
  `\\?\UNC\server\share` all give `''` and end the loop above.
- The parent of a top level entry is the absolute root, so `os.parent_dir(r'C:\dir')`
  is `C:\`, never the drive relative `C:`.
- A single element with no directory in it has no parent, so `file.v` gives `''`.
- A Windows drive relative path (`C:`, `C:file.v`, `C:dir\file.v`) gives `''` as
  well, however many components it has. It resolves against the current
  directory *of that drive*, which is state the caller cannot see, and so does
  every one of its ancestors, so none of them is safe to hand back.

Each step is guaranteed to make progress: trailing separators name the same
directory, so they are ignored, and `os.parent_dir('/a/b/')` is `/a` rather than
`/a/b`. A separator is any byte the platform accepts as one, so a Windows path
may mix `/` and `\` and the last separator of either kind decides the parent.

`os.path_rel()` goes the other way: given a base and a target, it returns the
path that leads from one to the other. It is the function to reach for instead of
stripping a common prefix by hand, which gets the number of `..` wrong as soon as
the two paths share no prefix at all:

```v ignore
css := os.path_rel('/srv/app', '/srv/app/static/main.css') or { panic(err) } // 'static/main.css'
up := os.path_rel('/srv/app/logs', '/srv/app/static') or { panic(err) }      // '../static'
```

Both paths are normalized first, so `.` comes back for two spellings of the same
path, and `..` is collapsed before anything is compared. The separator in the
result is the platform's, so on Windows the results above are `static\main.css`
and `..\static`. Two cases have no answer and return an error rather than a
misleading path: when one path is absolute and the other is not, and when, after
the leading components it shares with the target, the base still contains `..`
(the base climbs higher above the starting directory than the target does). A
`..` in the target is fine, so `os.path_rel('a', '../b')` is `../../b`, and so is
a `..` the two paths share: `os.path_rel('../a', '../b')` is `../b`.

`os.path_rel()` is purely lexical: it does not access the filesystem, resolve
symlinks or use the working directory, so `a/link/..` collapses to `a` even if
`link` is a symlink. Pass the paths through `os.real_path()` or `os.abs_path()`
first if that matters (this is also why mixing an absolute and a relative path is
an error).

On Windows the two paths must also be on the same volume, since `C:\a` cannot be
reached from `D:\b` by changing directory.

On Windows, `os.uname()` leaves `release` and `version` empty if the `ver` command
fails or does not report a numeric version. Localized version labels are accepted.

### Walking a tree

`os.utime(path, actime, modtime)` changes access and modification times for files
and directories using Unix timestamps in seconds. On Windows, it accepts Unicode
paths and reports Win32 error codes. Timestamps must use positive `FILETIME` tick counts below
2^63. The zero value (1601-01-01 00:00:00 UTC) is rejected because Windows treats it as
"leave unchanged".

On Windows, `os.stat()` reports pre-1970 file and directory timestamps as negative Unix
timestamps, including when the path reaches the target through a symbolic link.
For regular files, Windows `os.lstat()` reads the hard link count from the file handle.

On Windows, `os.rm()` clears a file's read-only attribute for deletion while preserving
its other attributes. It rejects long paths ending in reserved device names such as
`NUL.txt` unless the caller explicitly uses a device or extended path prefix.
If removal fails, it attempts to restore the original attributes
and reports the removal error. `os.rmdir()` and `os.rmdir_all()` also remove read-only
directories on Windows, and leave the attributes as they were when the removal fails.
`os.rmdir_all()` continues after deletion errors and
returns the first failure's message and code.

A plain Windows path cannot reach an item whose name ends in a dot or a space, or is that of
a device such as `NUL`. `os.windows_extended_path()`, which exists only on Windows, gives a
path the `\\?\` form, through which such items below it are reached, except that a share may
refuse the names of devices. Not every path gets that form: check that the result starts with
`\\?\` before you pass it to `os.rmdir_all()` to remove a folder that can hold such names.

`os.walk()` reports files only, and `os.walk_with_context()` reports directories
too but cannot skip them, so neither lets you say "do not descend into this one",
and a large tree has to be read in full. `os.walk_dir()` reports every entry,
directories included, and lets the callback prune:

```v ignore
os.walk_dir('/srv/app', fn (path string, entry os.WalkDirEntry) os.WalkDirAction {
	if err := entry.err {
		eprintln('skipping ${path}: ${err}')
		return .proceed
	}
	if entry.is_dir && entry.name in ['.git', 'node_modules', 'target'] {
		return .skip_dir // the directory is reported, its contents are never read
	}
	if !entry.is_dir && entry.name.ends_with('.v') {
		println(path)
	}
	return .proceed
}) or { panic(err) }
```

Returning `.stop` ends the walk where it stands. Entries are visited in lexical
order and the root is reported first. Symlinks are reported but never followed,
a symlinked root included; pass `os.real_path(root)` to walk what it points to.

`entry.err` is set in two cases. An entry that cannot be stat'ed, such as a
missing root, arrives with `is_dir` left false, so a callback cannot accidentally
descend into something unreadable. A directory that cannot be listed is reported
a second time, with `entry.err` set and `is_dir` still true; returning `.stop`
from that report ends the walk, anything else moves on to its next sibling.

To accumulate state across calls, pass a method of a `mut` local, as in
`os.walk_dir(root, c.visit)`, or capture a reference (`mut c := &Counter{}`): a
closure that captures `[mut n]` only updates its own copy, see
[Closures](https://github.com/vlang/v/blob/master/doc/docs.md#closures).

Only `os.walk_dir()` and `os.glob()` sort. `os.ls()` returns the entries of a directory
in the order the operating system reports them, and `os.walk()`, `os.walk_ext()` and
`os.walk_with_context()` visit each directory in that order. It differs between platforms
and filesystems: NTFS usually lists names alphabetically without regard to case, while on
APFS or ext4 the order looks arbitrary. Sort the result when a stable order is needed:

```v
import os

mut entries := os.ls('.')!
entries.sort()
println(entries)
```

### Blocking contracts and safe cleanup

Calls that wait on IO, pipes, or child processes block without a timeout unless the
function name or documentation says otherwise. This includes `fd_read`, `fd_write`,
`fd_slurp`, `fd_read_into`, `Pipe.read`, `Pipe.write`, `Pipe.write_string`, `Pipe.slurp`,
`Process.wait`, `Process.stdin_write`, `Process.stdout_slurp`, `Process.stderr_slurp`,
`system`, `system_args`, `exec`, `execute`, `exec_opt`, `execute_opt`, and their
`_or_panic`/`_or_exit` variants. `fd_is_pending`, `Process.is_pending`, and
`Process.stdout_read` check for available data without waiting.

`os.util.exec_with_timeout(args, milliseconds)` provides a bounded wait on a child's
result; it does not kill the child when the timeout elapses. `os.filelock.wait_acquire`
bounds its polling by the given timeout and has `try_acquire` for a single attempt.

For manual memory management, `Result.release()` and `Process.release()` free the same
storage as their `unsafe free()` methods and then clear the owned fields, so a second
call or a later drop is safe. `fd_read_into(fd, mut buf)` wraps `fd_read` with a
bounds-checked slice and a result error; `Mmap.bytes_range(start, n)` wraps the unsafe
`Mmap.bytes()` view with bounds checks and an owned copy.

### Running commands

Use `os.exec(['program', 'arg 1', 'arg 2'])` when the command and its arguments
are separate values. It runs the program directly without invoking a shell, so
spaces and shell metacharacters inside arguments are passed literally. Pass raw
arguments without `os.quoted_path()` or shell escaping.

`os.exec_opt(args)` returns an error on failure. `os.exec_or_panic(args)` and
`os.exec_or_exit(args)` report failures by panicking or exiting. Use
`os.system_args(args)` to inherit standard streams and return only the exit code.
`os.util.exec_with_timeout(args, milliseconds)` returns `none` when the timeout
elapses; it does not terminate the child process.

For configuration values such as a tool name followed by options,
`os.split_args(text)!` parses quoting into literal arguments without shell expansion.
Keep data such as paths and URLs as separate array elements rather than interpolating
it into the configuration string.

The string APIs `os.execute`, `os.raw_execute`, `os.system`, `os.execute_opt`,
`os.execute_or_panic`, `os.execute_or_exit`, and `os.util.execute_with_timeout` are
deprecated because command strings can allow shell injection. Streaming shell commands
through `os.start_new_command` or `os.Command.start` is also deprecated; use
`os.start_new_command_args(args)` instead. It returns a `CommandArgs` stream with
`read_line()`, `eof`, `close()`, and `exit_code`. `read_line()` waits for a complete
line or the end of the output pipe, including when the child pauses between writes.

With the C backend and `-ownership`, `os.new_owned_process(program)` creates a synchronous
descriptor that takes ownership of the executable name. Use `set_args(args)` to transfer
literal arguments before calling `wait()`. The first wait runs the child and returns its
exit code. Further waits return the same code. The descriptor releases its resources at
scope exit, including when the child was never started. The path returned by `filename()`
borrows from the descriptor.

For more control, use `os.new_process(program)` and `process.set_args(args)`.
These arguments are literal on Windows too: `%PATH%` stays `%PATH%`, and quotes
and trailing backslashes are preserved. Expand environment variables explicitly
with `os.getenv()` when that is intended.

The deprecated `os.execute` and `os.raw_execute` APIs capture both standard streams
without adding shell redirections to the command. Explicit redirections control each stream:
`>file` redirects stdout while stderr remains captured; `>file 2>&1` sends both to the file.
Windows shell output retains significant trailing spaces, including those produced by `echo`.

Call `process.wait()` before `process.close()`, including after `process.signal_kill()`.
On POSIX systems, waiting reaps the killed child and records its signal exit status.
Repeated waits preserve the exit status already collected by `wait()` or `is_alive()`.
On Unix, `process.run_stopped()` waits for the child to stop before executing its program.
Call `process.signal_continue()` after completing any parent-side setup.

Set `process.use_pgroup = true` before `run()` to start the child in a new process group,
which `process.signal_pgkill()` ends as a whole. On Unix, `process.use_setsid = true`
makes the child call `setsid()` before executing its program, like Go's
`SysProcAttr.Setsid`: it leads a new session without a controlling terminal, and a new
process group, so `signal_pgkill()` works as with `use_pgroup`, which it implies.
The child creates its session itself, so a `signal_pgkill()` right after `run()` can
miss it: first wait until the child is running, for example until it prints a ready line.
On Windows `use_setsid` has no effect.

The C backend supports `Process` with `-freestanding` and `-syscalls` on Linux
AMD64/ARM64 and macOS AMD64. Executable lookup, arguments, and environment vectors
are prepared before `fork`; the child uses typed syscalls without allocating.
Pipe and fork failures set `status` to `.aborted`, `pid` and `code` to `-1`, and
record the error in `err`. Child setup or exec failures exit with code 1 and
report a numeric errno on the child's stderr. Closing a Process releases its
pipe descriptors; call `wait()` to collect a child that was successfully forked.
macOS ARM64 continues to use its libSystem Process implementation.

On Windows, `Result.exit_code` and `Process.code` interpret the child's 32-bit exit
status as a signed value: `0x80000000` becomes `-2147483648` and `0xFFFFFFFF` becomes
`-1`. Check `Process.status` to distinguish a completed child returning `-1` from
a process that has not exited. On POSIX systems, normal exit codes range from 0 to 255.

When shell syntax is required, invoke the shell explicitly with an argument array.
A shell still interprets its script as code: use a fixed script with positional
arguments for data, and never interpolate untrusted values into the script.
On Windows, shell builtins and batch scripts likewise require an explicit shell.
For example, `os.exec(['cmd', '/d', '/c', 'echo', 'hello'])` runs the `echo` builtin.

---

### Error codes

The `IError` returned by the failing `os.*` functions carries a message produced by the
platform's `strerror()`/`FormatMessage()`, so the message text is not the same on every
system. Check the error with a predicate instead:

```v
import os

path := 'no_such_file.txt'
if st := os.stat(path) {
	println('${path} has ${st.size} bytes')
} else {
	if os.is_not_exist(err) {
		println('${path} does not exist')
	}
}
```

`os.is_not_exist`, `os.is_exist` and `os.is_permission_denied` accept every code the
platform may use for that condition. Checking the error is also what avoids the extra
`os.exists()` call that would otherwise be a time-of-check/time-of-use race.

`os.rename(src, dst)` uses the exact destination path and replaces an existing file,
including on Windows. It supersedes `os.replace_file`. Renaming a file onto a directory
fails. On POSIX a directory can replace an empty directory. Use `os.mv(src, dst)` to move
a file or directory into a directory or across volumes. If a rename fails, the copy fallback
keeps the source directory name. Moving `pkg` into an existing `into` directory merges its
contents into `into/pkg` if that directory exists. It refuses to merge through a symbolic
link at `into/pkg`.

On Windows a cross-volume rename returns
`ERROR_NOT_SAME_DEVICE` (17), which `os.is_exist` also recognizes as `EEXIST`.

In default builds, `os.rename` and `os.rename_dir` include the system error description in
`err.msg()`. Use `err.code()` or the predicates above to classify the failure across locales.

On POSIX systems, the `os.*` functions report a C `errno` value. On Windows, the functions
built on the C runtime (for example `os.stat`, `os.rm`, `os.read_file`, `os.open`,
`os.create`, `os.write_file`, `os.chdir` and `os.truncate`) report a C `errno`
value too, while the ones built on the Win32 API (`os.mkdir`, `os.rmdir`, `os.ls`,
`os.symlink`, `os.link` and `os.rename`) report a Win32 error code. The
`os.error_code_*` constants hold one of these codes for a condition, so prefer the
predicates over comparing `err.code()` with them.

`os.utime`, `os.symlink` and `os.link` preserve the Windows API's error code when they fail,
so duplicate targets and missing paths can be classified with these predicates.
`os.hostname` and `os.loginname` also preserve their Win32 error codes on failure.

---

### Security advice related to TOCTOU attacks

A few `os` module functions can lead to the **TOCTOU** vulnerability if used incorrectly.
**TOCTOU** (Time-of-Check-to-Time-of-Use problem) can occur when a file, folder or similar
is checked for certain specifications (e.g. read, write permissions) and a change is made
afterwards.
In the time between the initial check and the edit, an attacker can then cause damage.
The following example shows an attack strategy on the left and an improved variant on the right
so that **TOCTOU** is no longer possible.

**Example** <br>
*Hint*: `os.create()` opens a file in write-only mode

<table>
<tr>
<td>Possibility for TOCTOU attack</td>
<td>TOCTOU not possible</td>
</tr>
<tr>
<td>

```v ignore
if os.is_writable("file") {
    // time to make a quick attack
    // (e.g. symlink /etc/passwd to `file`)

    mut f := os.create('path/to/file')!
    // do something with file
    f.close()
}
```

</td>
<td>

```v ignore
mut f := os.create('path/to/file') or {
    println("file not writable")
}

// file is locked
// do something with file

f.close()
```

</td>
</tr>
</table>

To create a file only if it does not exist yet, use the `x` mode of `os.open_file`, with `w`
or `a`, instead of checking `os.exists` first. The file is created atomically, and opening
fails if the path exists at that moment. On Unix, the umask still applies to the permissions.

```v ignore
mut f := os.open_file('path/to/data.db', 'wx', 0o600) or {
    eprintln('cannot create the file: ${err}')
    return
}
defer {
    f.close()
}
```

To open a path without following a link as its final component, use `os.open_file_opts`
with `no_follow: true`. It closes the check-then-open race of readers that verify a path
is inside a root before opening it: a link swapped in after the check makes the open fail
instead of escaping the root. On Windows a symbolic link or junction as the final
component is rejected the same way. Other paths open as they do without `no_follow`;
on Windows that means a plain directory fails to open. `no_follow` is not available in
`-freestanding` builds.

`File.stat()` returns the metadata of the open descriptor (`fstat`), so it describes the
file that was opened even if its path is renamed or replaced afterwards. On POSIX, its
`dev` and `inode` match `os.lstat()` of the path when nothing was swapped between the
open and the stat.

**Proven affected functions** <br>
The following functions should be used with care and only when used correctly.

- os.is_readable()
- os.is_writable()
- os.is_executable()
- os.is_link()

`get_line()` removes CRLF and LF line endings from standard input on every platform.

Windows process exit codes and disk usage use the SDK's `DWORD` and `ULARGE_INTEGER`
output types. These bindings keep Clang's incompatible pointer diagnostics enabled.

On Windows, `exec` and `Process` accept an absolute executable path without an extension.
They use that exact file when it exists, then try the same path with `.exe` appended.
Explicit extensions are preserved.

On Windows, `os.get_error_msg` removes the trailing CR/LF line break from system
messages. Error text returned by operations using it retains the message's punctuation.

### Child process output

On Windows, `os.exec()` captures bytes from successful child-pipe reads only. Closing the output
pipe does not append a previous chunk again. Commands with no output return an empty output string.
Both capture-pipe handles are released after execution, including when starting the child fails.

### Writing files

`os.write_file`, `os.write_bytes`, `os.write_file_array` and `os.write_lines` report errors
that occur when closing a buffered output stream, including a full disk. A failed write can
leave a partial file. Successful close does not guarantee persistence across a power loss.

`os.write_file_array()` closes its file even when writing fails, including when a device is full
or a pipe reader closes. The write error is still returned to the caller.

`os.cp` reports source read failures as `cp: failed to read from <source>` and closes both files.

### File identity and user directories

`is_absolute` requires a drive root or UNC volume on Windows. Drive-relative paths such as
`C:file` and paths rooted on the current drive such as `/file` return false. `volume_name`
returns the drive or UNC root on Windows and an empty string elsewhere.

`same_file(a, b)` follows symbolic links and compares filesystem object identity. It supports
Unicode paths and directories on Windows; missing or inaccessible paths return an error.
`copy_file(src, dst)` follows source links, copies contents and basic permission bits (`0o777`),
and reports read, write, or permission-setting errors. Copying to the source or a hard link to it
is rejected.

`user_home_dir` uses a nonempty `HOME` on POSIX or `USERPROFILE` on Windows, where
`HOMEDRIVE` plus `HOMEPATH` is a fallback. `user_cache_dir` and `user_config_dir` use
`LOCALAPPDATA` and `APPDATA` on Windows, falling back to `AppData/Local` and `AppData/Roaming`.
On POSIX they use nonempty, absolute `XDG_CACHE_HOME` and `XDG_CONFIG_HOME`; empty values
fall back to `~/.cache` and `~/.config`. Variables from the other platform are ignored.

### Experimental vlibc file operations

With `-d vlibc`, Unix C builds use the experimental raw syscall runtime for `read_file`,
`read_bytes`, `write_file`, `write_bytes`, and `exists`. This applies to hosted builds and
`-freestanding` builds. Hosted builds retain the normal C runtime startup.
Hosted `-d vlibc` also uses the syscall runtime for `ls`, `mkdir`, `rmdir`, `rm`, and `rename`.
The destination passed to `rename` is an exact path. `rm` removes empty directories
and removes symlinks without following them.
New files use mode `0666` filtered by the process umask. Read and write errors retain their
POSIX error codes; interrupted operations retry. `exists` follows symbolic links.
Hosted builds also use the syscall runtime for `chdir` and `getwd` with `-d vlibc`.
See [the vlibc runtime notes](../builtin/README.vlibc.md) for supported platforms and limitations.

### `-freestanding` backend

With `-freestanding` (and without `-d vlibc`), the os module keeps its API while linking no
libc: file, environment and process calls go through builtin's `bf_*` layer, which makes raw
syscalls through each target's runtime (`builtin/linux_bare`, `freebsd_bare`, `netbsd_bare`,
`dragonfly_bare`, `macos_bare`, `solaris_bare`, and `freestanding_d_freestanding.c.v` for the
native backends), following the shapes of Zig's `std/os/linux.zig` (per-arch syscall tables,
raw `syscall0..syscall6` entries, and kernel errnos normalized to the Linux numbers).
`-syscalls` uses the same layer in a libc-linked build. This covers the file and environment
core: `open_file`, `open`, `create`, the standard files in `stdin`/`stdout`/`stderr`,
`File.read/2` and the write/read/seek surface of `os.File`, `write_file`, `read_file`,
`read_bytes`, `write_bytes`, `rename`, `truncate`, `mkdir`, `ls`, `rm`,
`rmdir`, `chmod`, `stat`, `lstat`, `exists`, `is_file`, `is_dir`, `is_executable`,
`is_writable`, `getwd`, `chdir`, `executable`, `getpid`, `getppid`, `uname`, `getenv`, and
`environ`, plus the process calls `fork`, `execve` and `wait4`. Error strings come from an
in-module errno table instead of `strerror(3)`, `last_error` reads the runtime's errno, and
`sleep_ms` and the `os.fd_*` calls go through syscalls as well. On illumos, `wait4` follows its
libc: it is emulated with `waitid` and fills only the approximate times in `rusage`.
New files created by `create`, `write_file`, or `write_bytes` use mode `0666`, filtered by the
process umask. Writing an existing file preserves its permission bits.

`real_path` resolves components and symbolic links in filesystem order, using the
freestanding stat/readlink surface without requiring procfs. As in hosted POSIX builds,
it returns a copy of the original input when resolution fails (including missing files,
non-directory components, and symlink loops). macOS ARM64 retains its libSystem resolver.

`setenv`/`unsetenv` return -1, because the startup environment snapshot in the kernel is immutable
and a freestanding process has no saved envp block to rewrite. Operations that need libc (for
example `system`, `exec`, `mmap`, threads) pull libc symbols at link time, which
`-nostdlib` then reports as missing-symbol errors; A freestanding build stops supporting
such functions when they are used.
