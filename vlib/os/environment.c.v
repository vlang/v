// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
@[has_globals]
module os

$if !((freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment) ? {
	import sync

	// os_env_mutex serializes access to the process environment. The C
	// library's getenv/setenv/unsetenv mutate and return pointers into a
	// process-wide table that is not safe to change while another thread
	// reads it.
	__global os_env_mutex sync.Mutex
}

fn os_env_lock() {
	$if !((freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment) ? {
		os_env_mutex.lock()
	}
}

fn os_env_unlock() {
	$if !((freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment) ? {
		os_env_mutex.unlock()
	}
}

fn C.getenv(&char) &char

// C.GetEnvironmentStringsW & C.FreeEnvironmentStringsW are defined only on windows
fn C.GetEnvironmentStringsW() &u16

fn C.FreeEnvironmentStringsW(&u16) i32

@[manualfree]
fn environment_getenv_opt(key string) ?string {
	// Hosted builds keep reading libc's live environment even when `-d vlibc`
	// is set: vlibc has no mutable environment table yet, and its helpers
	// read the startup snapshot from /proc/self/environ, which cannot see
	// os.setenv/os.unsetenv changes. Reads and writes must use the same table.
	unsafe {
		$if windows {
			kw := key.to_wide()
			defer {
				unsafe { free(voidptr(kw)) }
			}
			s := C._wgetenv(kw)
			if s == 0 {
				return none
			}
			return string_from_wide(s)
		} $else {
			s := C.getenv(&char(key.str))
			if s == nil {
				return none
			}
			// Note: C.getenv *requires* that the result be copied.
			return cstring_to_vstring(s)
		}
	}
}

fn environment_setenv(name string, value string, overwrite bool) int {
	$if windows {
		format := '${name}=${value}'.to_wide()
		defer {
			unsafe { free(voidptr(format)) }
		}
		if overwrite || environment_getenv_opt(name) == none {
			unsafe {
				return C._wputenv(format)
			}
		}
		// Like POSIX setenv, keeping an existing variable (even an empty one) succeeds.
		return 0
	} $else {
		unsafe {
			return C.setenv(&char(name.str), &char(value.str), overwrite)
		}
	}
}

fn environment_unsetenv(name string) int {
	$if windows {
		format := '${name}='.to_wide()
		defer {
			unsafe { free(voidptr(format)) }
		}
		return C._wputenv(format)
	} $else {
		return C.unsetenv(&char(name.str))
	}
}

fn environment_environ() map[string]string {
	// TODO how to declare Virtual C globals?
	// const C.environ &&char
	mut res := map[string]string{}
	$if windows {
		estrings := C.GetEnvironmentStringsW()
		res = environ_from_wide_block(estrings)
		if estrings != unsafe { nil } {
			C.FreeEnvironmentStringsW(estrings)
		}
	} $else {
		// As in getenv_opt, hosted builds read libc's live table even with
		// `-d vlibc`, so the map reflects setenv/unsetenv mutations.
		// if anything belongs to an unsafe block, this abomination absolutely does.
		start := unsafe { &&char(voidptr(C.environ)) }
		if start == unsafe { nil } { return res }
		mut i := 0
		for {
			x := unsafe { start[i] }
			if x == 0 {
				break
			}
			eline := unsafe { cstring_to_vstring(x) }
			eq_index := eline.index_u8(`=`)
			if eq_index > 0 {
				res[eline[0..eq_index]] = eline[eq_index + 1..]
			}
			i++
		}
	}
	return res
}

// getenv returns the value of the environment variable named by the key.
// If there is not one found, it returns an empty string ''.
pub fn getenv(key string) string {
	return getenv_opt(key) or { '' }
}

// getenv_opt returns the value of a given environment variable.
// Returns `none` if the environment variable does not exist.
@[manualfree]
pub fn getenv_opt(key string) ?string {
	$if (freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment ? {
		// Syscall-only runtimes supply their own environment storage.
		v, found := fsys_getenv(key)
		return if found { v } else { none }
	} $else {
		os_env_lock()
		defer { os_env_unlock() }
		return environment_getenv_opt(key)
	}
}

// setenv sets the value of an environment variable with `name` to `value`.
pub fn setenv(name string, value string, overwrite bool) int {
	$if (freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment ? {
		$if freestanding && (linux || (macos && amd64)) && !native {
			return fsys_environment_set(name, value, overwrite)
		} $else {
			return -1
		}
	} $else {
		os_env_lock()
		defer { os_env_unlock() }
		return environment_setenv(name, value, overwrite)
	}
}

// unsetenv clears an environment variable with `name`.
pub fn unsetenv(name string) int {
	$if (freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment ? {
		$if freestanding && (linux || (macos && amd64)) && !native {
			return fsys_environment_unset(name)
		} $else {
			return -1
		}
	} $else {
		os_env_lock()
		defer { os_env_unlock() }
		return environment_unsetenv(name)
	}
}

// environ returns a map of all the current environment variables.
// See: https://linux.die.net/man/5/environ for Unix platforms.
// See: https://docs.microsoft.com/bg-bg/windows/win32/api/processenv/nf-processenv-getenvironmentstrings
// for Windows OS.
pub fn environ() map[string]string {
	$if (freestanding || syscalls) && !(macos && arm64) && !v_bare_system_environment ? {
		$if freestanding && (linux || (macos && amd64)) && !native {
			return fsys_environment_all()
		}
		$if linux {
			return fsys_proc_environ_map()
		}
		return bf_environ()
	} $else {
		os_env_lock()
		defer { os_env_unlock() }
		return environment_environ()
	}
}

// environ_from_wide_block reads a NUL-separated Windows UTF-16 environment block.
fn environ_from_wide_block(block &u16) map[string]string {
	mut res := map[string]string{}
	if block == unsafe { nil } {
		return res
	}
	mut p := unsafe { block }
	// Walk the block in UTF-16 code units: each entry is NUL-terminated,
	// so find the terminator directly instead of advancing by the
	// decoded string's UTF-8 byte length, which overshoots on any
	// non-ASCII entry and mis-parses the rest of the block.
	for unsafe { *p } != 0 {
		mut end := unsafe { p }
		for unsafe { *end } != 0 {
			unsafe { end = end + 1 }
		}
		eline := unsafe { string_from_wide(p) }
		eq_index := eline.index_u8(`=`)
		if eq_index > 0 {
			res[eline[0..eq_index]] = eline[eq_index + 1..]
		}
		unsafe { p = end + 1 }
	}
	return res
}
