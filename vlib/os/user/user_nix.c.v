module user

import os

#include <pwd.h>
#include <errno.h>

struct C.passwd {
	pw_name   &char
	pw_passwd &char
	pw_uid    u32
	pw_gid    u32
	pw_gecos  &char
	pw_dir    &char
	pw_shell  &char
}

fn C.geteuid() u32
fn C.getpwnam_r(&char, &C.passwd, &char, uint, &&C.passwd) i32
fn C.getpwuid_r(u32, &C.passwd, &char, uint, &&C.passwd) i32

const max_passwd_buf = 1048576
const init_passwd_buf = 16384

fn make_user(pw &C.passwd) User {
	// Copy strings before the caller releases the reentrant lookup buffer.
	unsafe {
		mut username := ''
		if !isnil(pw.pw_name) {
			username = cstring_to_vstring(pw.pw_name)
		}
		mut name := ''
		if !isnil(pw.pw_gecos) {
			name = cstring_to_vstring(pw.pw_gecos)
		}
		if name == '' {
			name = username
		}
		mut home := ''
		if !isnil(pw.pw_dir) {
			home = cstring_to_vstring(pw.pw_dir)
		}
		if home == '' {
			home = os.home_dir()
		}
		return User{
			uid:      pw.pw_uid.str()
			gid:      pw.pw_gid.str()
			username: username
			name:     name
			home_dir: home
		}
	}
}

fn lookup_by_uid(uid u32) !User {
	mut buflen := init_passwd_buf
	for {
		mut buf := []u8{len: buflen}
		defer {
			// make_user copies every returned string out of this scratch buffer.
			unsafe { buf.free() }
		}
		mut pwd := C.passwd{}
		mut result := &C.passwd(unsafe { nil })
		rc := C.getpwuid_r(uid, &pwd, unsafe { &char(buf.data) }, uint(buflen), &result)
		if rc == 0 && !isnil(result) {
			return make_user(&pwd)
		}
		if rc == C.ERANGE {
			buflen *= 2
			if buflen > max_passwd_buf {
				return error('user: passwd buffer too large')
			}
			continue
		}
		return error('user: unknown uid ${uid}')
	}
}

fn lookup_by_name(name string) !User {
	if name.contains('\x00') {
		return error('user: unknown user ${name}')
	}
	mut buflen := init_passwd_buf
	for {
		mut buf := []u8{len: buflen}
		defer {
			// make_user copies every returned string out of this scratch buffer.
			unsafe { buf.free() }
		}
		mut pwd := C.passwd{}
		mut result := &C.passwd(unsafe { nil })
		rc := C.getpwnam_r(name.str, &pwd, unsafe { &char(buf.data) }, uint(buflen), &result)
		if rc == 0 && !isnil(result) {
			return make_user(&pwd)
		}
		if rc == C.ERANGE {
			buflen *= 2
			if buflen > max_passwd_buf {
				return error('user: passwd buffer too large')
			}
			continue
		}
		return error('user: unknown user ${name}')
	}
}

// current returns the effective user, using environment data if the UID is unknown.
pub fn current() !User {
	uid := C.geteuid()
	if u := lookup_by_uid(uid) {
		return u
	} else {
		if !err.msg().contains('unknown uid') {
			return err
		}
		mut username := os.getenv('USER')
		if username == '' {
			username = os.getenv('LOGNAME')
		}
		if username == '' {
			username = os.loginname() or { '' }
		}
		home := os.home_dir()
		return User{
			uid:      uid.str()
			gid:      ''
			username: username
			name:     username
			home_dir: home
		}
	}
}

// lookup returns the account with the given login name.
pub fn lookup(name string) !User {
	return lookup_by_name(name)
}

// lookup_id returns the account for a decimal unsigned 32-bit UID.
pub fn lookup_id(uid string) !User {
	return lookup_by_uid(parse_uid(uid)!)
}

fn parse_uid(uid string) !u32 {
	if uid == '' {
		return error('user: invalid uid ${uid}')
	}
	// Strictly parse the decimal UID: uid.int() silently yields 0 for
	// '', 'not-a-uid' or '0suffix', which would look up UID 0 instead.
	// Linux uid_t is 32-bit unsigned, so accept the full 0..4294967295
	// range instead of imposing a signed-int cutoff.
	mut n := u64(0)
	for c in uid.bytes() {
		if c < `0` || c > `9` {
			return error('user: invalid uid ${uid}')
		}
		d := u64(c - `0`)
		if n > (u64(4294967295) - d) / 10 {
			return error('user: invalid uid ${uid}')
		}
		n = n * 10 + d
	}
	return u32(n)
}
