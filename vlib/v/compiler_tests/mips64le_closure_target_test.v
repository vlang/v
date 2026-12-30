import os

const vexe = @VEXE

struct MipsClosureResult {
	output    string
	exit_code int
	c_source  string
}

fn compile_closure_probe_for_arch(name string, arch string, source string) MipsClosureResult {
	dir := os.join_path(os.vtmp_dir(), 'v3_mips64le_closure_${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	src := os.join_path(dir, 'probe.v')
	os.write_file(src, source) or { panic(err) }
	out := os.join_path(dir, 'probe.c')
	res := os.exec([vexe, '-nocache', '-os', 'linux', '-arch', arch, '-o', out, src])
	return MipsClosureResult{
		output:    res.output
		exit_code: res.exit_code
		c_source:  os.read_file(out) or { '' }
	}
}

const capturing_fn_source = 'module main

fn main() {
	value := 12
	callback := fn [value] () int {
		return value
	}
	println(callback())
}
'

// Tests in this file run sequentially. Compile each shared input on first use
// so either test in a pair can also run on its own.
struct MipsClosureProbe {
	name   string
	source string
mut:
	result ?MipsClosureResult
}

fn (mut probe MipsClosureProbe) compile() MipsClosureResult {
	if result := probe.result {
		return result
	}
	result := compile_closure_probe_for_arch(probe.name, 'mips64le', probe.source)
	probe.result = result
	return result
}

const mips64le_literal_probe = &MipsClosureProbe{
	name:   'fn_literal'
	source: capturing_fn_source
}

const mips64le_plain_probe = &MipsClosureProbe{
	name:   'plain'
	source: 'module main

fn main() {
	println(42)
}
'
}

fn test_mips64le_rejects_capturing_fn_literal() {
	mut probe := mips64le_literal_probe
	res := probe.compile()
	assert res.exit_code != 0, res.output
	assert res.output.contains('capturing closures are not supported'), res.output
	// The rejected build must never carry PowerPC instructions to mips64le.
	assert !res.c_source.contains('0x7c, 0x08, 0x02, 0xa6'), 'PPC thunk bytes reached mips64le C'
	assert !res.c_source.contains('0x94, 0x21, 0xff, 0xf0'), 'PPC get_data bytes reached mips64le C'
}

fn test_mips64le_rejects_method_value_closure() {
	res := compile_closure_probe_for_arch('method_value', 'mips64le', 'module main

struct Counter {
	value int
}

fn (c Counter) get() int {
	return c.value
}

fn main() {
	counter := Counter{ value: 7 }
	callback := counter.get
	println(callback())
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('capturing closures are not supported'), res.output
}

// test_mips64le_library_closure_names_function checks that a closure created in library code
// (here the mbedtls SNI callback that `net.http` pulls in) is reported with the module-qualified
// function name, since there is no user source position to point at.
fn test_mips64le_library_closure_names_function() {
	res := compile_closure_probe_for_arch('library', 'mips64le', 'module main

import net.http

fn main() {
	_ := http.Request{}
}
')
	assert res.exit_code != 0, res.output
	assert res.output.contains('capturing closures are not supported'), res.output
	assert res.output.contains('(in mbedtls.SSLListener.'), res.output
}

fn test_mips64le_user_closure_keeps_location_without_function_name() {
	mut probe := mips64le_literal_probe
	res := probe.compile()
	assert res.exit_code != 0, res.output
	assert res.output.contains('probe.v:'), res.output
	assert !res.output.contains('(in '), res.output
}

fn test_mips64le_generates_c_without_ppc_thunk_bytes_without_closures() {
	mut probe := mips64le_plain_probe
	res := probe.compile()
	assert res.exit_code == 0, res.output
	assert !res.c_source.contains('0x7c, 0x08, 0x02, 0xa6'), res.c_source
	assert !res.c_source.contains('0x94, 0x21, 0xff, 0xf0'), res.c_source
}

fn test_mips64le_accepts_non_capturing_fn_literal_argument() {
	res := compile_closure_probe_for_arch('map_literal', 'mips64le', 'module main

fn main() {
	b := [1].map(fn (x int) int {
		return x * 2
	})
	println(b)
}
')
	assert res.exit_code == 0, res.output
	assert !res.output.contains('capturing closures are not supported'), res.output
}

fn test_mips64le_accepts_non_capturing_fn_literal_callback() {
	res := compile_closure_probe_for_arch('callback_literal', 'mips64le', 'module main

fn apply(f fn () int) int {
	return f()
}

fn main() {
	println(apply(fn () int {
		return 3
	}))
}
')
	assert res.exit_code == 0, res.output
	assert !res.output.contains('capturing closures are not supported'), res.output
}

// test_mips64le_headerless_c_compiles checks the generated C against clang's mips64el n64
// target: the headerless preamble must have a struct stat layout (and the other per-arch
// tables) for MIPS instead of stopping at an `#error`.
fn test_mips64le_headerless_c_compiles() {
	clang := os.find_abs_path_of_executable('clang') or {
		eprintln('skipping: clang is not available')
		return
	}
	mut probe := mips64le_plain_probe
	res := probe.compile()
	assert res.exit_code == 0, res.output
	assert !res.c_source.contains('#include <'), 'the probe is expected to use the headerless preamble'
	dir := os.join_path(os.vtmp_dir(), 'v3_mips64le_syntax_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	c_file := os.join_path(dir, 'probe.c')
	// glibc n64 values; see <bits/struct_stat.h>, <bits/fcntl.h>, <asm/errno.h> and
	// <asm/socket.h> for mips64el-linux-gnuabi64.
	checks := '
_Static_assert(sizeof(struct stat) == 216, "struct stat size");
_Static_assert(__builtin_offsetof(struct stat, st_ino) == 24, "st_ino");
_Static_assert(__builtin_offsetof(struct stat, st_size) == 72, "st_size");
_Static_assert(__builtin_offsetof(struct stat, st_mtime) == 104, "st_mtime");
_Static_assert(__builtin_offsetof(struct stat, st_blocks) == 152, "st_blocks");
_Static_assert(sizeof(struct epoll_event) == 16, "epoll_event");
_Static_assert(sizeof(struct termios) == 52, "termios");
_Static_assert(O_CREAT == 0x100 && O_NONBLOCK == 0x80 && O_APPEND == 0x8, "open flags");
_Static_assert(EINPROGRESS == 150 && ETIMEDOUT == 145, "errno");
_Static_assert(SOCK_STREAM == 2 && SOL_SOCKET == 0xffff && SO_REUSEADDR == 4, "sockets");
_Static_assert(MAP_ANONYMOUS == 0x800 && SIGCONT == 25 && SYS_getrandom == 5313, "misc");
'
	os.write_file(c_file, res.c_source + checks) or { panic(err) }
	cc := os.exec([clang, '-target', 'mips64el-linux-gnuabi64', '-fsyntax-only', '-w', c_file])
	if cc.output.contains('unknown target') || cc.output.contains('No available targets') {
		eprintln('skipping: clang has no MIPS target')
		return
	}
	assert cc.exit_code == 0, cc.output
}

fn test_other_targets_still_emit_capturing_closures() {
	res := compile_closure_probe_for_arch('amd64', 'amd64', capturing_fn_source)
	assert res.exit_code == 0, res.output
	assert res.c_source.contains('closure__closure_thunk'), res.c_source
}

fn test_mips64le_comptime_arch_aliases() {
	aliases := ['mips64', 'mips64el', 'mips64le']
	mut source := 'module main\n\nfn main() {\n'
	for alias in aliases {
		source += '\t\$if ${alias} { println("${alias}_branch_selected") } \$else { println("wrong_branch") }\n'
	}
	source += '}\n'
	res := compile_closure_probe_for_arch('comptime_aliases', 'mips64le', source)
	assert res.exit_code == 0, res.output
	for alias in aliases {
		assert res.c_source.contains('${alias}_branch_selected'), res.c_source
	}
	assert !res.c_source.contains('wrong_branch'), res.c_source
}
