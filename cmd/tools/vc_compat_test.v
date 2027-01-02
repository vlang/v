import os
import v.util.winpath

fn test_vc_compat_cache_bridge_preserves_the_first_publisher_when_links_are_denied() ! {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_cache_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot.c')
	executable := os.join_path(root, 'snapshot')
	temporary := os.join_path(root, 'temporary.o')
	destination := os.join_path(root, 'cached.o')
	cc := os.getenv_opt('CC') or { 'cc' }
	flags := ['-std=c99', '-Werror', '-o', executable]
	for headerless in ['', '__V_HEADERLESS_LIBC', 'CUSTOM_DEFINE_v3_headerless_bootstrap'] {
		text := vc_compat_cache_snapshot(headerless)
		os.write_file(source, text)!
		os.write_file(temporary, 'first object')!
		baseline := os.exec([cc, ...flags, source])
		assert baseline.exit_code == 0, baseline.output
		denied := os.exec([executable, temporary, destination, '1'])
		assert denied.exit_code == 77, denied.output
		assert !os.exists(destination)
		assert os.read_file(temporary)! == 'first object'
		checked := os.exec(['sh', os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh'), source,
			cc, ...flags])
		assert checked.exit_code == 0, '${headerless}: ${checked.output}'
		first := os.exec([executable, temporary, destination, '1'])
		assert first.exit_code == 0, first.output
		assert os.read_file(destination)! == 'first object'
		assert !os.exists(temporary)
		os.write_file(temporary, 'late object')!
		late := os.exec([executable, temporary, destination, '0'])
		assert late.exit_code == 0, late.output
		assert os.read_file(destination)! == 'first object'
		assert !os.exists(temporary)
		assert os.read_file(source)! == text
		os.rm(destination)!
	}
}

fn test_vc_compat_cache_bridge_only_changes_the_old_publication_call() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_cache_filter_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot.c')
	filter := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.awk')
	text := vc_compat_cache_snapshot('')
	os.write_file(source, text)!
	without_root := os.exec(['env', 'V_BOOTSTRAP_VROOT=', 'awk', '-f', filter, source])
	assert without_root.exit_code == 0, without_root.output
	assert without_root.output == text
	// The include stays an opaque path, including a checkout containing spaces.
	checkout := os.join_path(root, 'checkout with spaces')
	os.symlink(os.real_path(@VEXEROOT), checkout)!
	command := ['env', 'V_BOOTSTRAP_VROOT=${checkout}', 'awk', '-f', filter, source]
	filtered := os.exec(command)
	assert filtered.exit_code == 0, filtered.output
	assert filtered.output.count('static __v_result v_bootstrap_cache_link(') == 1
	assert filtered.output.contains('#include "${checkout}/vlib/v/driver/native_object_cache.h"')
	assert filtered.output.contains('__v_result result = v_bootstrap_cache_link(temporary, destination);')
	assert filtered.output.contains('return os__link(temporary, destination);\n}\nconst char *embedded = "os__link(temporary, destination)";')
	assert os.read_file(source)! == text
	filtered_source := os.join_path(root, 'filtered.c')
	os.write_file(filtered_source, filtered.output)!
	cc := os.getenv_opt('CC') or { 'cc' }
	for linux in [true, false] {
		flags := if linux { []string{} } else { ['-U__linux__'] }
		compiled := os.exec([cc, '-std=c99', '-Werror', ...flags, '-fsyntax-only', filtered_source])
		assert compiled.exit_code == 0, compiled.output
	}
	os.write_file(source, text.replace('__v_result_bool', '__Vr_bool'))!
	compact := os.exec(command)
	assert compact.exit_code == 0, compact.output
	assert compact.output == filtered.output.replace('__v_result_bool', '__Vr_bool')
	for current in [
		text.replace('__v_result result = os__link(temporary, destination);', '__v_result result = driver__link_native_c_object(temporary, destination);'),
		text.replace('driver__publish_native_c_object(', 'other_publication('),
	] {
		os.write_file(source, current)!
		unchanged := os.exec(command)
		assert unchanged.exit_code == 0, unchanged.output
		assert unchanged.output == current
	}
}

fn vc_compat_cache_snapshot(headerless string) string {
	text := '#define _GNU_SOURCE
#include <errno.h>
#include <stdbool.h>
#include <stdlib.h>
#include <unistd.h>
typedef struct { unsigned char *str; } string;
typedef struct { bool ok; int err; } __v_result;
typedef struct { bool ok; bool value; int err; } __v_result_bool;
static int denied_link(const char *source, const char *destination) {
    (void)source;
    (void)destination;
    errno = EACCES;
    return -1;
}
#define link denied_link
__v_result os__link(string temporary, string destination) {
    if (link((char*)temporary.str, (char*)destination.str) == 0)
        return (__v_result){.ok = true};
    return (__v_result){.ok = false, .err = errno};
}
__v_result unrelated_link(string temporary, string destination) {
    return os__link(temporary, destination);
}
const char *embedded = "os__link(temporary, destination)";
__v_result_bool driver__publish_native_c_object(string temporary, string destination) {
    __v_result result = os__link(temporary, destination);
    if (!result.ok) {
        if (access((char*)destination.str, F_OK) == 0) {
            unlink((char*)temporary.str);
            return (__v_result_bool){.ok = true, .value = false};
        }
        return (__v_result_bool){.ok = false, .err = result.err};
    }
    unlink((char*)temporary.str);
    return (__v_result_bool){.ok = true, .value = true};
}
int main(int argc, char **argv) {
    if (argc != 4) return 90;
    string temporary = {(unsigned char*)argv[1]};
    string destination = {(unsigned char*)argv[2]};
    __v_result_bool result = driver__publish_native_c_object(temporary, destination);
    if (!result.ok) return 77;
    if (result.value != atoi(argv[3])) return 78;
    return unrelated_link(temporary, destination).ok ? 79 : 0;
}
'
	if headerless == '' {
		return text
	}
	// Headerless snapshots own these libc declarations. Including fcntl.h or
	// unistd.h after them would introduce conflicting types and prototypes.
	return '#define ${headerless} 1\n' + text.replace('#include <stdlib.h>', 'int atoi(const char *);')
		.replace('#include <unistd.h>', 'typedef long long off_t;
struct flock { int snapshot_layout; };
struct stat { int snapshot_layout; };
struct iovec { int snapshot_layout; };
int link(char *, char *);
long syscall(long, ...);
int access(char *, int);
int unlink(char *);
#define F_OK 0')
		.replace('static int denied_link(const char *source, const char *destination)', 'static int denied_link(char *source, char *destination)')
}

fn test_vc_compat_uses_portable_machosign_when_native_helpers_are_missing() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_machosign_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot.c')
	executable := os.join_path(root, 'snapshot')
	script := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh')
	filter := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.awk')
	cc := os.getenv_opt('CC') or { 'cc' }
	// These conditional blocks match the affected Linux-generated snapshot.
	// The portable implementations also make error propagation observable.
	text := '#define CUSTOM_DEFINE_cross
typedef unsigned char u8;
typedef long __v_int;
typedef const char* string;
typedef _Bool bool;
typedef struct { int ok; int err; } __v_result;
static int hashed;
bool machosign__fastc_hash_code_pages(u8* data, u8* hashes, __v_int start, __v_int end, __v_int limit) {
    hashed = 1;
    return 1;
}
__v_result machosign__fastc_sign_macho_adhoc_buffered(string path) {
    return (__v_result){.ok = path != 0, .err = 37};
}
void hash_pages(void) {
    u8* data_ptr = 0;
    u8* hashes_ptr = 0;
    __v_int n_pages = 1, code_limit = 1;
    #if (defined(__APPLE__) && !defined(__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__))
    {
        fastc_hash_code_pages_native(data_ptr, hashes_ptr, n_pages, code_limit);
    }
    #else
    {
        machosign__fastc_hash_code_pages(data_ptr, hashes_ptr, 0, n_pages, code_limit);
    }
    #endif
}
__v_result machosign__sign_adhoc(string path) {
    #if (defined(__APPLE__) && !defined(__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__))
    {
        fastc_sign_macho_adhoc_mapped(path);
    }
    #else
    {
        __v_result result = machosign__fastc_sign_macho_adhoc_buffered(path);
        if (!result.ok) return result;
    }
    #endif
    return (__v_result){.ok = 1};
}
const char* embedded = "fastc_hash_code_pages_native(data_ptr, hashes_ptr, n_pages, code_limit);";
const char* embedded_hash_decl = "void fastc_hash_code_pages_native(u8*, u8*, __v_int, __v_int);";
const char* embedded_signer_decl = "void fastc_sign_macho_adhoc_mapped(string);";
int main(void) {
    hash_pages();
    if (!hashed || !machosign__sign_adhoc("valid").ok) return 1;
    __v_result failed = machosign__sign_adhoc(0);
    return failed.ok || failed.err != 37;
}
'
	os.write_file(source, text)!
	flags := ['-std=c99', '-Werror=implicit-function-declaration', '-D__APPLE__',
		'-U__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__']
	broken := os.exec([cc, ...flags, '-fsyntax-only', source])
	assert broken.exit_code != 0
	assert broken.output.contains('fastc_hash_code_pages_native'), broken.output
	assert broken.output.contains('fastc_sign_macho_adhoc_mapped'), broken.output
	checked := os.exec(['sh', script, source, cc, ...flags, '-o', executable])
	assert checked.exit_code == 0, checked.output
	assert os.exec([executable]).exit_code == 0
	assert os.read_file(source)! == text
	filtered := os.exec(['awk', '-f', filter, source])
	assert filtered.exit_code == 0, filtered.output
	assert filtered.output.contains('const char* embedded = "fastc_hash_code_pages_native(data_ptr, hashes_ptr, n_pages, code_limit);";')
	assert filtered.output.contains('const char* embedded_hash_decl = "void fastc_hash_code_pages_native(u8*, u8*, __v_int, __v_int);";')
	assert filtered.output.contains('const char* embedded_signer_decl = "void fastc_sign_macho_adhoc_mapped(string);";')
	// A native snapshot with declarations for the helpers needs no repair.
	native := 'void fastc_hash_code_pages_native(u8*, u8*, __v_int, __v_int);\nvoid fastc_sign_macho_adhoc_mapped(string);\n'
	valid := text.replace('static int hashed;', native + 'static int hashed;')
	os.write_file(source, valid)!
	valid_native := os.exec([cc, ...flags, '-fsyntax-only', source])
	assert valid_native.exit_code == 0, valid_native.output
	for unchanged in [valid, text.replace('#define CUSTOM_DEFINE_cross\n', ''),
		text.replace('machosign__fastc_hash_code_pages(', 'other_hash('),
		text.replace('machosign__fastc_sign_macho_adhoc_buffered(', 'other_signer(')] {
		os.write_file(source, unchanged)!
		result := os.exec(['awk', '-f', filter, source])
		assert result.exit_code == 0, result.output
		assert result.output == unchanged
	}
}

fn test_vc_compat_matches_the_native_memory_file_qualifier() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_memory_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot with spaces.c')
	executable := os.join_path(root, 'snapshot')
	script := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh')
	filter := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.awk')
	cc := os.getenv_opt('CC') or { 'cc' }
	embedded := 'const char *embedded = "int v_linux_memory_file(char* name);";\n'
	main := 'int main(void) { return v_linux_memory_file("vc") != 118 || embedded[0] != 105; }\n'
	for definition_const in [false, true] {
		for prototype_const in [false, true] {
			// Only the historical const-definition/non-const-prototype pair is
			// broken. The opposite mismatch is not a supported snapshot shape.
			if !definition_const && prototype_const {
				continue
			}
			definition_type := if definition_const { 'const char*' } else { 'char*' }
			prototype_type := if prototype_const { 'const char*' } else { 'char*' }
			text := 'static int v_linux_memory_file(${definition_type} name) { return name[0]; }\nint v_linux_memory_file(${prototype_type} name);\n' +
				embedded + main
			os.write_file(source, text)!
			original := os.exec([cc, '-std=c99', '-fsyntax-only', source])
			assert (original.exit_code == 0) == (definition_const == prototype_const), original.output
			filtered := os.exec(['awk', '-f', filter, source])
			assert filtered.exit_code == 0, filtered.output
			assert filtered.output.contains(embedded), filtered.output
			if definition_const == prototype_const {
				assert filtered.output == text
			}
			mut command := ['sh', script, source, cc, '-std=c99', '-Werror', '-o', executable]
			// Exercise an empty linker tail with the historical mismatched pair.
			if definition_const != prototype_const {
				command << '--'
			}
			checked := os.exec(command)
			assert checked.exit_code == 0, checked.output
			ran := os.exec([executable])
			assert ran.exit_code == 0, ran.output
			assert os.read_file(source)! == text
		}
	}
}

fn test_vc_compat_preserves_linux_prctl_and_skips_it_elsewhere() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'snapshot.c')
	script := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh')
	// The second include is already guarded, as in newer snapshots. The nested
	// block checks that the filter keeps the entire failure path Linux-only.
	text := '#include <sys/prctl.h>\n#if defined(__linux__)\n#include <sys/prctl.h>\n#endif\nint main(void) {\n\tif (prctl(PR_SET_PDEATHSIG, 0, 0, 0, 0) != 0) {\n\t\tif (1) {\n\t\t\treturn 1;\n\t\t}\n\t}\n\treturn 0;\n}\n'
	os.write_file(source, text)!

	// Use only preprocessing: the host C compiler can exercise both target
	// conditions without cross-compilation libraries or a Linux prctl header.
	os.mkdir_all(os.join_path(root, 'sys'))!
	os.write_file(os.join_path(root, 'sys', 'prctl.h'), '#define PR_SET_PDEATHSIG 1\n')!
	cc := os.getenv_opt('CC') or { 'cc' }
	for linux in [false, true] {
		flags := if linux { '-D__linux__ -U__ANDROID__' } else { '-U__linux__' }
		preprocessed := os.exec(['sh', '${script}', source, cc, '-E', '-P',
			...(os.split_args(flags) or { panic(err) }), '-I' + '${root}'])
		assert preprocessed.exit_code == 0, preprocessed.output
		assert preprocessed.output.contains('prctl(') == linux
		assert preprocessed.output.contains('return 1;') == linux
		assert preprocessed.output.contains('return 0;')
	}
	// A missing Linux header must also be harmless to a macOS bootstrap.
	os.rm(os.join_path(root, 'sys', 'prctl.h'))!
	checked := os.exec(['sh', '${script}', source, cc, '-fsyntax-only', '-U__linux__'])
	assert checked.exit_code == 0, checked.output
	assert os.read_file(source)! == text
	assert os.ls(root)!.sorted() == ['snapshot.c', 'sys']

	// Preserve compiler argv, including spaces, and report compiler failures.
	compiler := os.join_path(root, 'compiler fixture.sh')
	args := os.join_path(root, 'args.txt')
	os.write_file(compiler, '#!/bin/sh\nstatus=$1\nshift\noutput=$1\nshift\nprintf \'%s\\n\' "$@" > "$output"\ncat >/dev/null\nexit "$status"\n')!
	command := 'sh ${os.quoted_path(script)} ${os.quoted_path(source)} sh ${os.quoted_path(compiler)}'
	failed := os.exec([...(os.split_args(command) or { panic(err) }), '37', '${args}',
		'flag with spaces'])
	assert failed.exit_code == 37, failed.output
	assert os.read_file(args)! == 'flag with spaces\n-x\nc\n-\n'

	// Do not let a changed snapshot format leave the rest of the file inside
	// a silently unterminated platform guard.
	os.write_file(source, '\tif (prctl(PR_SET_PDEATHSIG, 0, 0, 0, 0) != 0) {\n')!
	malformed := os.exec([...(os.split_args(command) or { panic(err) }), '0', '${args}'])
	assert malformed.exit_code != 0
	assert malformed.output.contains('Unterminated prctl block')
}

fn test_vc_compat_supplies_missing_darwin_path_max() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_darwin_path_max_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot.c')
	filter := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.awk')
	script := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh')
	cc := os.getenv_opt('CC') or { 'cc' }
	fallback := '#if defined(__APPLE__) && !defined(__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__)\n' +
		'#ifndef fsys_darwin_path_max\n#define fsys_darwin_path_max 1024\n#endif\n#endif\n'
	body := '#if defined(__APPLE__) && !defined(__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__)\n' +
		'int path_length(int length) { return length >= fsys_darwin_path_max; }\n#endif\n'
	for definition in ['', '#define fsys_darwin_path_max 1024\n'] {
		text := definition + body
		os.write_file(source, text)!
		filtered := os.exec(['awk', '-f', filter, source])
		assert filtered.exit_code == 0, filtered.output
		if definition == '' {
			assert filtered.output == fallback + text, filtered.output
		} else {
			assert filtered.output == text, filtered.output
		}
		// Preprocess both sides of the Darwin guard without target libraries.
		for apple in [false, true] {
			flags := if apple {
				'-D__APPLE__'
			} else {
				'-U__APPLE__ -U__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__'
			}
			checked := os.exec(['sh', script, source, cc, '-E', '-P',
				...(os.split_args(flags) or { panic(err) })])
			assert checked.exit_code == 0, checked.output
			assert checked.output.contains('>= 1024') == apple, checked.output
		}
		assert os.read_file(source)! == text
	}
}

fn test_vc_compat_make_uses_the_single_snapshot() {
	$if windows {
		return
	}
	make := os.find_abs_path_of_executable('gmake') or {
		os.find_abs_path_of_executable('make') or { panic(err) }
	}
	for target in ['Darwin', 'Linux', 'FreeBSD', 'OpenBSD'] {
		// Platform simulation must not derive the legacy macOS bootstrap from
		// another host's kernel version (for example Linux 6.x).
		result := os.exec(['${make}', '-n', '-C', @VEXEROOT, 'local=1', '_SYS=' + '${target}',
			'TCCARCH=amd64', 'LEGACY=', 'VEXE=./v', 'all'])
		assert result.exit_code == 0, result.output
		// The recipe compiles through a shell function, so the command can be indented.
		assert result.output.split_into_lines().any(it.trim_left(' \t').starts_with('sh "./cmd/tools/vc_compat.sh" "./vc/v.c"')), result.output
		assert !result.output.contains('-o v1 ./vc/v.c'), result.output
		if target == 'OpenBSD' {
			assert result.output.contains('cmd/tools/openbsd_vc_compat.c'), result.output
		}
		assert !result.output.contains('v_macos.c')
	}
}

fn test_vc_compat_peak_rss_matches_i64_on_linux_and_macos() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_peak_rss_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot with spaces.c')
	script := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh')
	cc := os.getenv_opt('CC') or { 'cc' }
	for spelling in ['long', 'long long'] {
		for scope in ['V_PEAK_RSS_SCOPE', 'static', 'static inline'] {
			text := 'typedef ${spelling} i64;\n#define V_PEAK_RSS_SCOPE\n${scope} long long v_bench_peak_rss_kb(void) { return 42; }\ni64 v_bench_peak_rss_kb(void);\n'
			os.write_file(source, text)!
			original := os.exec([cc, '-std=c99', '-fsyntax-only', source])
			assert (original.exit_code == 0) == (spelling == 'long long'), original.output
			checked := os.exec(['sh', script, source, cc, '-std=c99', '-fsyntax-only'])
			assert checked.exit_code == 0, checked.output
			assert os.read_file(source)! == text
		}
	}
	// Current snapshots and embedded source strings must pass through unchanged.
	current := 'typedef long i64;\n#define V_PEAK_RSS_INT i64\n#define V_PEAK_RSS_SCOPE\nV_PEAK_RSS_SCOPE V_PEAK_RSS_INT v_bench_peak_rss_kb(void) { return 42; }\ni64 v_bench_peak_rss_kb(void);\nconst char *embedded = "V_PEAK_RSS_SCOPE long long v_bench_peak_rss_kb(void) {";\n'
	os.write_file(source, current)!
	filtered := os.exec(['awk', '-f', os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.awk'),
		source])
	assert filtered.exit_code == 0, filtered.output
	assert filtered.output == current
	checked := os.exec(['sh', script, source, cc, '-std=c99', '-fsyntax-only'])
	assert checked.exit_code == 0, checked.output
	// Bootstrap snapshots may contain string literals with non-UTF-8 bytes.
	bytes := [u8(0xff), u8(0xfe)].bytestr()
	os.write_file(source, current + 'const char *binary = "${bytes}";\n')!
	binary_checked := os.exec(['env', 'LC_ALL=en_US.UTF-8', 'sh', script, source, cc, '-std=c99',
		'-fsyntax-only'])
	assert binary_checked.exit_code == 0, binary_checked.output
}

fn test_vc_compat_portable_makefile_streams_the_snapshot() {
	$if windows {
		return
	}
	make := os.find_abs_path_of_executable('make') or { panic(err) }
	result := os.exec([make, '-f', 'Makefile', '-n', '-C', @VEXEROOT, 'v'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('sh cmd/tools/vc_compat.sh vc/v.c'), result.output
	assert !result.output.contains('bash cmd/tools/vc_compat.sh'), result.output
}

fn test_vc_compat_runs_with_a_posix_shell_and_no_bash_in_path() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_posix_${os.getpid()}')
	bin := os.join_path(root, 'bin')
	tmp := os.join_path(root, 'tmp')
	os.mkdir_all(bin)!
	os.mkdir_all(tmp)!
	defer { os.rmdir_all(root) or {} }
	// Prefer dash so Bash extensions are rejected even on a host whose sh is Bash.
	shell := os.find_abs_path_of_executable('dash') or {
		os.find_abs_path_of_executable('sh')!
	}
	os.symlink(shell, os.join_path(bin, 'sh'))!
	for utility in ['awk', 'dirname', 'mktemp', 'mkfifo', 'rm', 'cat', 'printf'] {
		path := os.find_abs_path_of_executable(utility)!
		os.symlink(path, os.join_path(bin, utility))!
	}
	source := os.join_path(root, 'snapshot with spaces.c')
	text := 'V_PEAK_RSS_SCOPE long long v_bench_peak_rss_kb(void) { return 42; }\n'
	os.write_file(source, text)!
	compiler := os.join_path(root, 'compiler with spaces.sh')
	os.write_file(compiler, '#!/bin/sh\noutput=$1\nshift\nprintf \'%s\\n\' "$@" > "$output.args"\ncat > "$output"\n')!
	output := os.join_path(root, 'filtered.c')
	command := ['env', 'PATH=${bin}', 'TMPDIR=${tmp}', 'sh',
		os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh'), source, 'sh', compiler, output,
		'--', '-lfixture', 'link input with spaces']
	checked := os.exec(command)
	assert checked.exit_code == 0, checked.output
	assert os.read_file(output)! == text.replace('long long', 'i64')
	assert os.read_file('${output}.args')! == '-x\nc\n-\n-x\nnone\n-lfixture\nlink input with spaces\n'
	assert os.ls(tmp)!.len == 0
	// A successful consumer must not hide a failed filter.
	os.write_file(source, '\tif (prctl(PR_SET_PDEATHSIG, 0, 0, 0, 0) != 0) {\n')!
	malformed := os.exec(command)
	assert malformed.exit_code != 0
	assert malformed.output.contains('Unterminated prctl block'), malformed.output
	assert os.ls(tmp)!.len == 0
	// A compiler that exits before reading stdin must not strand the filter.
	os.write_file(source, text.repeat(1000))!
	os.write_file(compiler, '#!/bin/sh\nexit 37\n')!
	failed := os.exec(command)
	assert failed.exit_code == 37, failed.output
	assert os.ls(tmp)!.len == 0
}

fn test_vc_compat_links_objects_and_libraries_after_the_streamed_source() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_object_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot.c')
	object_source := os.join_path(root, 'object.c')
	object := os.join_path(root, 'object with spaces.o')
	executable := os.join_path(root, 'snapshot')
	os.write_file(source, '#include <math.h>
int linked(void);
int main(void) {
    volatile double x = 1.0;
    return linked() != 42 || pow(x, 2.5) != 1.0;
}
')!
	os.write_file(object_source, 'int linked(void) { return 42; }\n')!
	cc := os.getenv_opt('CC') or { 'cc' }
	compiled := os.exec([cc, '-std=c99', '-Werror', '-c', object_source, '-o', object])
	assert compiled.exit_code == 0, compiled.output
	checked := os.exec(['sh', os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh'), source,
		cc, '-std=c99', '-Werror', '-fno-builtin', '-o', executable, '--', object, '-lm'])
	assert checked.exit_code == 0, checked.output
	ran := os.exec([executable])
	assert ran.exit_code == 0, ran.output
}

fn test_vc_compat_bridges_only_snapshots_without_native_uint() ! {
	root := os.join_path(os.vtmp_dir(), 'vc_compat_uint_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot with spaces.c')
	output := os.join_path(root, 'filtered.c')
	// C qualifier metadata already mentioned uint in old snapshots. It does
	// not mean the compiler recognizes it as a V primitive.
	legacy := 'u32 flat__source_type_usize;\nu32 types__qualify_source_type_uint;\n_SL(name, "usize", 5);\nconst string casts[] = {(string){"usize", 5, 1}};\nu8* malloc_noscan(ptrdiff_t n);\n_SL(alloc, "u8* malloc_noscan(ptrdiff_t n);", 31);\n_SL(copy, "void* memdup(void* src, ptrdiff_t sz);", 38);\n_SL(align, "void* memdup_align(void* src, ptrdiff_t sz, ptrdiff_t alignment);", 65);\nc__FlatGen__writeln(g, alloc);\nc__FlatGen__writeln(g, copy);\nc__FlatGen__writeln(g, align);\nconst char* embedded = "\\\"usize\\\", 5";\n'
	bytes := [u8(0xff), u8(0xfe)].bytestr()
	for declarations in ['', 'u32 flat__source_type_uint;\n'] {
		original := declarations + legacy + 'const char* binary = "${bytes}";\n'
		os.write_file(source, original)!
		mut filtered := ''
		$if windows {
			checked := os.exec([winpath.find_powershell()!, '-NoProfile', '-ExecutionPolicy', 'Bypass',
				'-File', os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat_uint.ps1'), '-Source',
				source, '-Destination', output])
			assert checked.exit_code == 0, checked.output
			filtered = os.read_file(output)!
		} $else {
			_ = output
			checked := os.exec(['env', 'LC_ALL=C', 'awk', '-f',
				os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.awk'), source])
			assert checked.exit_code == 0, checked.output
			filtered = checked.output
		}
		expected := if declarations == '' {
			original.replace('"usize", 5', '"uint", 4')
				.replace('c__FlatGen__writeln(g, alloc);', 'c__FlatGen__writeln(g, string__replace(alloc, (string){(u8*)"ptrdiff_t", 9, 1}, g->int_ct));')
				.replace('c__FlatGen__writeln(g, copy);', 'c__FlatGen__writeln(g, string__replace(copy, (string){(u8*)"ptrdiff_t", 9, 1}, g->int_ct));')
				.replace('c__FlatGen__writeln(g, align);', 'c__FlatGen__writeln(g, string__replace(align, (string){(u8*)"ptrdiff_t", 9, 1}, g->int_ct));')
		} else {
			original
		}
		assert filtered == expected
		assert os.read_file(source)! == original
	}
}

fn test_vc_compat_relocates_native_includes_without_expanding_headers() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_includes_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot.c')
	output := os.join_path(root, 'stream.c')
	compiler := os.join_path(root, 'compiler.sh')
	os.write_file(compiler, '#!/bin/sh\ncat > "$1"\n')!
	text := '#include "/home/runner/work/v/v/vlib/builtin/track_heap_checks.h"\n#include "C:\\runner\\v\\thirdparty\\stdatomic\\win\\atomic.h"\n#include "vlib/v/driver/native_object_cache.h" // helper\n#include "/opt/sdk/vendor.h"\n#include "local.h"\nconst char *literal = "vlib/builtin/track_heap_checks.h";\n'
	os.write_file(source, text)!
	script := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat.sh')
	filtered := os.exec(['sh', script, source, 'sh', compiler, output])
	assert filtered.exit_code == 0, filtered.output
	stream := os.read_file(output)!
	vroot := os.real_path(@VEXEROOT).replace('\\', '/')
	assert stream.contains('#include "${vroot}/vlib/builtin/track_heap_checks.h"')
	assert stream.contains('#include "${vroot}/thirdparty/stdatomic/win/atomic.h"')
	assert stream.contains('#include "${vroot}/vlib/v/driver/native_object_cache.h" // helper')
	assert stream.contains('#include "/opt/sdk/vendor.h"\n#include "local.h"')
	assert stream.contains('const char *literal = "vlib/builtin/track_heap_checks.h";')
	assert os.read_file(source)! == text
}

fn test_windows_vc_compat_relocates_includes_and_preserves_snapshot_bytes() ! {
	powershell := $if windows {
		winpath.find_powershell()!
	} $else {
		os.find_abs_path_of_executable('pwsh') or { return }
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'vc_compat_windows_includes_${os.getpid()}')
	checkout := os.join_path(root, 'checkout λ with spaces')
	tools := os.join_path(checkout, 'cmd', 'tools')
	os.mkdir_all(tools)!
	defer { os.rmdir_all(root) or {} }
	script := os.join_path(tools, 'vc_compat_uint.ps1')
	os.cp(os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat_uint.ps1'), script)!
	source := os.join_path(root, 'snapshot.c')
	output := os.join_path(root, 'filtered.c')
	unix_header := '/generator/v/vlib/builtin/core_windows.h'
	windows_header := r'C:\runner\v\thirdparty\stdatomic\win\atomic.h'
	cmd_header := '/generator/v/cmd/tools/helper.h'
	binary := [u8(0xff), u8(0xfe)].bytestr()
	relative_header := 'vlib/v/driver/native_object_cache.h'
	text := '#include "${unix_header}" // keep this comment\n#include "${windows_header}"\n#include "${cmd_header}"\n#include "${relative_header}" // helper\n#include "/opt/sdk/vendor.h"\n#include "local.h"\n#include <stdio.h>\nconst char *literal = "vlib/builtin/core_windows.h";\nconst char *binary = "${binary}";\n'
	os.write_file(source, text)!
	filtered := os.exec([powershell, '-NoProfile', '-ExecutionPolicy', 'Bypass', '-File', script,
		'-Source', source, '-Destination', output])
	assert filtered.exit_code == 0, filtered.output
	vroot := os.real_path(checkout).replace('\\', '/')
	expected := text.replace(unix_header, '${vroot}/vlib/builtin/core_windows.h')
		.replace(windows_header, '${vroot}/thirdparty/stdatomic/win/atomic.h')
		.replace(cmd_header, '${vroot}/cmd/tools/helper.h')
		.replace(relative_header, '${vroot}/${relative_header}')
	assert os.read_file(output)! == expected
	assert os.read_file(source)! == text
}

fn test_windows_arm64_release_reads_snapshot_from_shell_location() ! {
	powershell := os.find_abs_path_of_executable('pwsh') or { return }
	root := os.join_path(os.real_path(os.vtmp_dir()), 'vc_arm64_location_${os.getpid()}')
	checkout := os.join_path(root, 'checkout with spaces')
	tools := os.join_path(checkout, 'cmd', 'tools')
	os.mkdir_all(tools)!
	os.mkdir_all(os.join_path(checkout, 'vc'))!
	defer { os.rmdir_all(root) or {} }
	os.cp(os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat_uint.ps1'),
		os.join_path(tools, 'vc_compat_uint.ps1'))!
	snapshot := os.join_path(checkout, 'vc', 'v_win.c')
	output := os.join_path(root, 'filtered.c')
	text := 'const char *binary = "${[u8(0xff), u8(0xfe)].bytestr()}";\n'
	os.write_file(snapshot, text)!
	driver := os.join_path(root, 'location.ps1')
	os.write_file(driver, r'
param($ReleaseScript, $Checkout, $Destination)
$ErrorActionPreference = "Stop"
$tokens = $null
$errors = $null
$ast = [Management.Automation.Language.Parser]::ParseFile($ReleaseScript, [ref]$tokens, [ref]$errors)
if ($errors.Count) { throw ($errors | Out-String) }
$calls = @($ast.FindAll({
    param($node)
    $node -is [Management.Automation.Language.CommandAst] -and
        $node.GetCommandName() -eq "./cmd/tools/vc_compat_uint.ps1"
}, $true))
if ($calls.Count -ne 1) { throw "Expected one snapshot compatibility invocation" }
$root = $Checkout
$snapshot = $Destination
$oldDirectory = [Environment]::CurrentDirectory
Push-Location $root
try {
    [Environment]::CurrentDirectory = [IO.Path]::GetDirectoryName($Destination)
    & ([ScriptBlock]::Create($calls[0].Extent.Text))
} finally {
    [Environment]::CurrentDirectory = $oldDirectory
    Pop-Location
}
')!
	checked := os.exec([powershell, '-NoProfile', '-File', driver,
		os.join_path(@VEXEROOT, 'cmd', 'tools', 'builders', 'windows_arm64_release.ps1'), checkout,
		output])
	assert checked.exit_code == 0, checked.output
	assert os.read_file(output)! == text
	assert os.read_file(snapshot)! == text
}

fn test_windows_vc_compat_protects_source_type_scratch_arrays_from_small_macro() ! {
	powershell := $if windows {
		winpath.find_powershell()!
	} $else {
		os.find_abs_path_of_executable('pwsh') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'vc_compat_small_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'snapshot.c')
	output := os.join_path(root, 'filtered.c')
	executable := os.join_path(root, 'snapshot')
	for function_name in ['source_type_id', 'composite_source_type_id'] {
		text := '#define small char
#define __inline
typedef unsigned int u32;
typedef struct { int unused; } types__Type;
__inline u32 types__Type__${function_name}(types__Type* t) {
    u32 small[16] = {0};
    small[0] = 42;
    return small[0];
}
const char* embedded = "u32 types__Type__${function_name}(types__Type* t) {";
int main(void) { return types__Type__${function_name}(0) != 42 || embedded[0] != 117; }
'
		os.write_file(source, text)!
		filtered := os.exec([powershell, '-NoProfile', '-ExecutionPolicy', 'Bypass', '-File',
			os.join_path(@VEXEROOT, 'cmd', 'tools', 'vc_compat_uint.ps1'), '-Source', source,
			'-Destination', output])
		assert filtered.exit_code == 0, filtered.output
		assert os.read_file(source)! == text
		result := os.read_file(output)!
		assert result.contains('#ifdef small\n#undef small\n#endif\n__inline u32 types__Type__${function_name}')
		assert result.contains('const char* embedded = "u32 types__Type__${function_name}(types__Type* t) {";')
		$if !windows {
			cc := os.getenv_opt('CC') or { 'cc' }
			broken := os.exec([cc, '-std=c99', '-fsyntax-only', source])
			assert broken.exit_code != 0, broken.output
			compiled := os.exec([cc, '-std=c99', '-o', executable, output])
			assert compiled.exit_code == 0, compiled.output
			assert os.exec([executable]).exit_code == 0
		}
	}
}
