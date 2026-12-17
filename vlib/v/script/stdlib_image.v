module script

import crypto.sha256
import os
import v.pref

pub const stdlib_image_schema_version = 1
pub const stdlib_adapter_version = 'vsh-adapters-1'

// StdlibImageHeader stamps the embedded declaration-only stdlib interface image.
pub struct StdlibImageHeader {
pub:
	schema_version  int
	compiler_vhash  string
	target_os       string
	target_arch     string
	adapter_version string
	image_id        string
}

// qualified_stdlib_image_header returns the build-stamped identity for this image.
pub fn qualified_stdlib_image_header() StdlibImageHeader {
	host := pref.host_target()
	vhash := @VHASH
	os_iface := os_decl_interface()
	id_src := 'v${stdlib_image_schema_version}:${vhash}:${host.os}:${host.arch}:${stdlib_adapter_version}\x00${builtin_decl_interface}\x00${os_iface}'
	digest := sha256.hexhash(id_src)[..16]
	return StdlibImageHeader{
		schema_version:  stdlib_image_schema_version
		compiler_vhash:  vhash
		target_os:       host.os
		target_arch:     host.arch
		adapter_version: stdlib_adapter_version
		image_id:        'stdlib-${host.os}-${host.arch}-${digest}'
	}
}

// stdlib_image_compatible reports whether config may use the embedded stdlib image.
// The embedded image matches the compiled V root (@VEXEROOT) and runtime adapters;
// pass --no-stdlib-image when checking against in-place vlib edits without rebuilding vsh.
pub fn stdlib_image_compatible(config ProgramConfig) bool {
	if !config.allow_stdlib_image || config.user_defines.len > 0
		|| !target_matches_host(config.target, pref.host_target()) {
		return false
	}
	resolved := resolve_vroot(config)
	return resolved.len > 0 && os.real_path(resolved) == os.norm_path(@VEXEROOT)
}

// stdlib_module_interface returns the compact declaration interface for builtin or os.
pub fn stdlib_module_interface(mod_name string) ?string {
	return match mod_name {
		'builtin' { builtin_decl_interface }
		'os' { os_decl_interface() }
		else { none }
	}
}

fn os_decl_interface() string {
	path_consts := $if windows {
		"pub const path_separator = '\\\\'\npub const path_delimiter = ';'\n"
	} $else {
		"pub const path_separator = '/'\npub const path_delimiter = ':'\n"
	}
	return 'module os\n\npub const args = []string{}\n' + path_consts + os_decl_body
}

const builtin_decl_interface = 'module builtin

pub interface IError {
	msg() string
	code() int
}

pub fn (err IError) str() string { return "" }

pub struct Error {
}

pub fn (err Error) msg() string { return "" }
pub fn (err Error) code() int { return 0 }

struct MessageError {
pub:
	msg  string
	code int
}

pub fn (err MessageError) msg() string { return err.msg }
pub fn (err MessageError) code() int { return err.code }
pub fn (err MessageError) str() string { return err.msg }

pub struct string {
pub:
	str &u8 = unsafe { nil }
	len int
}

pub struct array {
pub:
	len int
	cap int
}

pub struct map {
pub:
	len int
}

pub fn print(s string) {}
pub fn println(s string) {}
pub fn eprint(s string) {}
pub fn eprintln(s string) {}
pub fn exit(code int) {}
pub fn panic(s string) {}
pub fn error(message string) IError { return MessageError{} }
pub fn error_with_code(message string, code int) IError { return MessageError{} }
pub fn int_str(n int) string { return "" }
pub fn i64_str(n i64) string { return "" }
pub fn u64_str(n u64) string { return "" }

pub fn (n int) str() string { return "" }
pub fn (n i8) str() string { return "" }
pub fn (n i16) str() string { return "" }
pub fn (n i32) str() string { return "" }
pub fn (n i64) str() string { return "" }
pub fn (n u8) str() string { return "" }
pub fn (n u16) str() string { return "" }
pub fn (n u32) str() string { return "" }
pub fn (n u64) str() string { return "" }
pub fn (n f32) str() string { return "" }
pub fn (n f64) str() string { return "" }
pub fn (b bool) str() string { return "" }

pub fn (s string) i64() i64 { return 0 }
pub fn (s string) str() string { return s }
pub fn (s string) contains(substr string) bool { return false }
pub fn (s string) starts_with(p string) bool { return false }
pub fn (s string) ends_with(p string) bool { return false }
pub fn (s string) all_after_last(sub string) string { return "" }
pub fn (s string) all_before_last(sub string) string { return "" }
pub fn (s string) trim_space() string { return "" }

pub fn (a &array) clone() array { return array{} }
pub fn (a array) first() voidptr { return unsafe { nil } }
pub fn (a array) last() voidptr { return unsafe { nil } }
pub fn (a array) contains(value voidptr) bool { return false }
pub fn (a array) index(value voidptr) int { return -1 }
pub fn (a []string) join(sep string) string { return "" }

pub fn (m &map) keys() array { return array{} }
pub fn (m &map) values() array { return array{} }
pub fn (m &map) clone() map { return map{} }
'

const os_decl_body = '
pub struct Result {
pub:
	exit_code int
	output    string
}

pub struct Stat {
pub:
	dev   u64
	inode u64
	mode  u32
	nlink u64
	uid   u32
	gid   u32
	rdev  u64
	size  u64
	atime i64
	mtime i64
	ctime i64
}

@[params]
pub struct CopyParams {
pub:
	fail_if_exists bool
}

@[params]
pub struct MvParams {
pub:
	overwrite bool = true
}

@[params]
pub struct MkdirParams {
pub:
	mode u32 = 0o777
}

@[params]
pub struct WalkParams {
pub:
	hidden bool
}

pub fn abs_path(path string) string { return "" }
pub fn base(path string) string { return "" }
pub fn chdir(path string) ! {}
pub fn chmod(path string, mode int) ! {}
pub fn cp(src string, dst string, config CopyParams) ! {}
pub fn cp_all(src string, dst string, overwrite bool) ! {}
pub fn dir(path string) string { return "" }
pub fn environ() map[string]string { return map[string]string{} }
pub fn exec(args []string) Result { return Result{} }
pub fn exec_opt(args []string) !Result { return Result{} }
pub fn exec_or_exit(args []string) Result { return Result{} }
pub fn exec_or_panic(args []string) Result { return Result{} }
pub fn executable() string { return "" }
@[deprecated: "use os.exec with an argument array; command strings can allow shell injection"]
pub fn execute(cmd string) Result { return Result{} }
@[deprecated: "use os.exec_opt with an argument array; command strings can allow shell injection"]
pub fn execute_opt(cmd string) !Result { return Result{} }
@[deprecated: "use os.exec_or_exit with an argument array; command strings can allow shell injection"]
pub fn execute_or_exit(cmd string) Result { return Result{} }
@[deprecated: "use os.exec_or_panic with an argument array; command strings can allow shell injection"]
pub fn execute_or_panic(cmd string) Result { return Result{} }
pub fn exists(path string) bool { return false }
pub fn exists_in_system_path(prog string) bool { return false }
pub fn expand_tilde_to_home(path string) string { return "" }
pub fn file_ext(opath string) string { return "" }
pub fn file_last_mod_unix(path string) i64 { return 0 }
pub fn file_name(path string) string { return "" }
pub fn file_size(path string) u64 { return 0 }
pub fn find_abs_path_of_executable(exe_name string) !string { return "" }
pub fn flush() {}
pub fn get_line() string { return "" }
pub fn get_lines() []string { return []string{} }
pub fn get_lines_joined() string { return "" }
pub fn get_raw_line() string { return "" }
pub fn get_raw_lines_joined() string { return "" }
pub fn getenv(key string) string { return "" }
pub fn getenv_opt(key string) ?string { return none }
pub fn getpid() int { return 0 }
pub fn getppid() int { return 0 }
pub fn getwd() string { return "" }
pub fn glob(patterns ...string) ![]string { return []string{} }
pub fn home_dir() string { return "" }
pub fn input(prompt string) string { return "" }
pub fn is_abs_path(path string) bool { return false }
pub fn is_dir(path string) bool { return false }
pub fn is_executable(path string) bool { return false }
pub fn is_file(path string) bool { return false }
pub fn is_link(path string) bool { return false }
pub fn is_readable(path string) bool { return false }
pub fn is_writable(path string) bool { return false }
pub fn join_path(base string, dirs ...string) string { return "" }
pub fn join_path_single(base string, elem string) string { return "" }
pub fn ls(path string) ![]string { return []string{} }
pub fn lstat(path string) !Stat { return Stat{} }
pub fn mkdir(path string, params MkdirParams) ! {}
pub fn mkdir_all(opath string, params MkdirParams) ! {}
pub fn mv(source string, target string, opts MvParams) ! {}
pub fn norm_path(path string) string { return "" }
pub fn quoted_path(path string) string { return "" }
@[deprecated: "use os.exec with an argument array; command strings can allow shell injection"]
@[unsafe]
pub fn raw_execute(cmd string) Result { return Result{} }
pub fn read_bytes(path string) ![]u8 { return []u8{} }
pub fn read_file(path string) !string { return "" }
pub fn read_lines(path string) ![]string { return []string{} }
pub fn readlink(path string) !string { return "" }
pub fn real_path(fpath string) string { return "" }
pub fn rm(path string) ! {}
pub fn rmdir(path string) ! {}
pub fn rmdir_all(path string) ! {}
pub fn setenv(name string, value string, overwrite bool) int { return 0 }
pub fn stat(path string) !Stat { return Stat{} }
pub fn symlink(target string, link_name string) ! {}
pub fn temp_dir() string { return "" }
pub fn unsetenv(name string) int { return 0 }
pub fn user_os() string { return "" }
pub fn vtmp_dir() string { return "" }
pub fn walk(path string, f fn (string)) {}
pub fn walk_ext(path string, ext string, opts WalkParams) []string { return []string{} }
pub fn write_file(path string, text string) ! {}
pub fn write_lines(path string, lines []string) ! {}
'
