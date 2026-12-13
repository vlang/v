import os
import time
import v.cmdexec

fn test_cached_builtin_survives_new_error_implementers_and_module_misses() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_cache_builtin_reuse_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Keep the compiler configuration and imported modules fixed while changing
	// the program's error implementations. Each file is a fresh test program.
	for index in 0 .. 3 {
		name := 'PayloadError${index}'
		source := os.join_path(root, 'program_${index}_test.v')
		os.write_file(source, '
import os
import strconv
struct ${name} {
	Error
	value int
}

fn (e ${name}) msg() string { return "payload " + e.value.str() }
fn (e ${name}) code() int { return e.value }
fn test_error_dispatch() {
	err := IError(${name}{value: 42})
	assert err.msg() == "payload 42"
	assert err.code() == 42
	assert err.str().contains("payload 42")
	assert strconv.atoi("42")! == 42
	assert os.getpid() > 0
}
')!
		result := cmdexec.run_in('env', ['-u', 'VEXE', '-u', 'VFLAGS', 'V3_CACHE_TRACE=1',
			'V3CACHE=${root}/cache', @VEXE, '-v', source], root)
		assert result.exit_code == 0, result.output
		if index == 0 {
			assert result.output.contains('Caching module builtin...'), result.output
		} else {
			assert !result.output.contains('Caching module builtin...'), result.output
			assert result.output.contains('object miss: module=os'), result.output
			// An imported object's interface signature can miss; that retry must
			// still parse the builtin declaration header rather than its sources.
			assert result.output.contains('.vh files:'), result.output
			assert !result.output.contains('/builtin/array.v'), result.output
		}
	}
}

fn test_cached_builtin_invalidates_for_colliding_error_dispatch_ids() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_cache_error_collision_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// The added names collide with Error, MessageError and None__, respectively.
	for index, declarations in ['',
		'
struct ABuecGy { Error }
struct A8n7fFM { Error }
struct AH8ogMV { Error }
'] {
		source := os.join_path(root, 'collision_${index}_test.v')
		os.write_file(source, declarations + '
struct ErrorHolder { err IError }
fn test_builtin_error_dispatch() {
	plain := IError(Error{})
	assert plain is Error
	assert plain.msg() == ""
	assert plain.code() == 0
	message := error_with_code("detail", 37)
	assert message is MessageError
	assert message.str() == "detail; code: 37"
	assert message.msg() == "detail"
	assert message.code() == 37
	none_error := ErrorHolder{err: none}
	assert none_error.err.str() == "none"
}
')!
		result := cmdexec.run_in('env', ['-u', 'VEXE', '-u', 'VFLAGS', 'V3CACHE=${root}/cache',
			@VEXE, '-v', source], root)
		assert result.exit_code == 0, result.output
		assert result.output.contains('Caching module builtin...'), result.output
	}
}

// cached_module_lines returns the `Caching module` lines of a `-v` build.
fn cached_module_lines(output string) []string {
	return output.split_into_lines().filter(it.starts_with('Caching module '))
}

// has_output_line reports whether the program printed `line` on its own line.
fn has_output_line(output string, line string) bool {
	return output.split_into_lines().any(it.trim_space() == line)
}

fn test_module_cache_reuses_artifacts_after_unbuilt_compiler_source_changes() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v cache compiler sources ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'v'))!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	compiler := os.join_path(root, 'v')
	os.cp(@VEXE, compiler)!
	os.cp(os.join_path(@VMODROOT, 'v.mod'), os.join_path(root, 'v.mod'))!
	for name in os.ls(os.join_path(@VMODROOT, 'vlib'))! {
		if name == 'v' {
			continue
		}
		from := os.join_path(@VMODROOT, 'vlib', name)
		to := os.join_path(root, 'vlib', name)
		if name == 'builtin' {
			// Keep builtin's @VEXEROOT in the isolated installation.
			os.cp_all(from, to, false)!
		} else {
			os.symlink(from, to)!
		}
	}
	os.symlink(os.join_path(@VMODROOT, 'thirdparty'), os.join_path(root, 'thirdparty'))!
	compiler_source := os.join_path(root, 'vlib', 'v', 'unused_compiler_source.v')
	os.write_file(compiler_source, 'module main\nfn compiler_placeholder() {}\n')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import strings\nfn main() { println(strings.repeat(120, 3)) }\n')!
	cache := os.join_path(root, 'cache')
	// `Caching module` is printed only with `-v` (or `-show-timings`).
	args := ['-u', 'VEXE', '-u', 'VFLAGS', 'V3CACHE=${cache}', compiler, '-v', '-cc', 'cc', 'run',
		source]
	first := cmdexec.run_in('env', args, root)
	assert first.exit_code == 0, first.output
	assert has_output_line(first.output, 'xxx'), first.output
	assert 'Caching module builtin...' in cached_module_lines(first.output), first.output
	cache_roots := os.ls(cache)!.filter(it.starts_with('v3_module_cache_'))
	assert cache_roots.len == 1, cache_roots.str()
	cache_root := os.join_path(cache, cache_roots[0])
	before := os.ls(cache_root)!
	// `.shared_objects` pools module objects across compiler builds.
	generations := before.filter(!it.starts_with('.'))
	assert generations.len == 1, before.str()

	os.write_file(compiler_source, 'module main\nfn changed_compiler_placeholder() {}\n')!
	second := cmdexec.run_in('env', args, root)
	assert second.exit_code == 0, second.output
	assert has_output_line(second.output, 'xxx'), second.output
	assert cached_module_lines(second.output).len == 0, second.output
	assert os.ls(cache_root)! == before

	// Program source changes still invalidate the program's cached artifacts.
	os.write_file(source, 'import strings\nfn main() { println(strings.repeat(121, 3)) }\n')!
	changed := cmdexec.run_in('env', args, root)
	assert changed.exit_code == 0, changed.output
	assert has_output_line(changed.output, 'yyy'), changed.output
	assert cached_module_lines(changed.output).len == 0, changed.output
}

// Cold and warm `-cc cc` builds exercise linkage of bundled C implementations.
// The owned native interfaces also have to reuse their cached V module objects.

const native_cache_vexe = os.join_path(@VMODROOT, 'v' + $if windows { '.exe' } $else { '' })

fn build_native_cache_program_twice(name string, source string, expected_output string, verify_reuse bool) {
	if !verify_reuse {
		os.find_abs_path_of_executable('cc') or {
			eprintln('skipping native module cache test: cc is unavailable')
			return
		}
	}
	root := os.join_path(os.vtmp_dir(), 'v3_native_module_cache_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source_path := os.join_path(root, '${name}.v')
	os.write_file(source_path, source) or { panic(err) }
	saved := os.environ()
	env_names := ['V3CACHE', 'V3_CACHE_TRACE', 'V3_CACHE_FORCE_SOURCE', 'VFLAGS', 'CFLAGS', 'LDFLAGS']
	defer {
		for env_name in env_names {
			if env_name in saved {
				os.setenv(env_name, saved[env_name], true)
			} else {
				os.unsetenv(env_name)
			}
		}
	}
	cache := os.join_path(root, 'cache')
	os.setenv('V3CACHE', cache, true)
	os.setenv('V3_CACHE_TRACE', '1', true)
	for env_name in env_names[2..] {
		os.unsetenv(env_name)
	}
	mut flags := ['-no-retry-compilation', '-cc', 'cc']
	if verify_reuse {
		flags << '-show-timings'
	}
	mut objects := map[string]string{}
	for attempt in ['cold', 'warm'] {
		output := os.join_path(root, '${name}_${attempt}')
		build := cmdexec.run_with_timeout(native_cache_vexe, [...flags, '-o', output, source_path],
			600_000)
		assert build.exit_code == 0, '${attempt} ${name} build:\n${build.output}'
		if verify_reuse {
			assert !build.output.contains('V3 module cache fallback'), build.output
			identities := native_cache_module_object_identities(cache) or { panic(err) }
			if attempt == 'cold' {
				assert identities.len > 1, '${name}: no module objects were cached'
				assert identities.keys().any(os.file_name(it).starts_with('${name}_')), '${name}: imported module was not cached'
				objects = identities.clone()
			} else {
				assert build.output.contains('monomorphize (cached)'), build.output
				assert identities == objects, '${name}: cached object identities changed'
			}
		}
		if expected_output.len == 0 {
			continue
		}
		run := cmdexec.run_with_timeout(output, [], 30_000)
		assert run.exit_code == 0, '${attempt} ${name} run:\n${run.output}'
		assert run.output.trim_space() == expected_output, '${attempt} ${name} run:\n${run.output}'
	}
}

fn native_cache_module_object_identities(cache string) !map[string]string {
	mut identities := map[string]string{}
	for object in os.walk_ext(cache, '.o') {
		// macOS can regenerate program units on a warm build while still reusing
		// every imported module object.
		name := os.file_name(object)
		if name.starts_with('program_main_') || name.starts_with('program_prefix_') {
			continue
		}
		info := os.stat(object)!
		identities[object] = '${info.dev}:${info.inode}:${info.size}:${info.mtime}:${info.ctime}'
	}
	return identities
}

fn test_szip_program_builds_cold_and_warm_with_the_module_cache() {
	build_native_cache_program_twice('szip', "import compress.szip
import os

fn main() {
	path := os.join_path(os.dir(os.executable()), 'cache_test.zip')
	mut zip := szip.open(path, .best_speed, .write) or { panic(err) }
	zip.open_entry('entry.txt') or { panic(err) }
	zip.write_entry('zip ok'.bytes()) or { panic(err) }
	zip.close_entry()
	zip.close()
	println(os.file_size(path) > 0)
}
",
		'true', false)
}

fn test_zstd_program_builds_cold_and_warm_with_the_module_cache() {
	build_native_cache_program_twice('zstd', "import compress.zstd

fn main() {
	packed := zstd.compress('zstd ok'.bytes()) or { panic(err) }
	println(zstd.decompress(packed) or { panic(err) }.bytestr())
}
",
		'zstd ok', $if windows { false } $else { true })
}

fn test_veb_native_interfaces_reuse_the_module_cache() {
	$if windows {
		return
	}
	build_native_cache_program_twice('veb', 'import veb
struct App { veb.Middleware[Context] }
struct Context { veb.Context }
pub fn (mut app App) index(mut ctx Context) veb.Result { return ctx.text("hello") }
fn main() {
 mut app := &App{}
 veb.run[App, Context](mut app, 18099)
}', '', true)
}

fn test_gg_program_builds_cold_and_warm_with_the_module_cache() {
	// Linking gg needs the platform graphics libraries but no display; the program
	// itself is not run.
	$if linux {
		if !os.exists('/usr/include/X11/Xlib.h') || !os.exists('/usr/include/GL/gl.h') {
			eprintln('skipping gg module cache test: X11 or OpenGL headers are unavailable')
			return
		}
	} $else $if !macos {
		return
	}
	build_native_cache_program_twice('gg', "import gg

fn main() {
	mut context := gg.new_context(width: 100, height: 100, window_title: 'native module cache')
	context.run()
}
",
		'', false)
}

fn test_cached_module_embedded_resources_refresh_after_changes_and_deletion() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'module_cache_embed_${os.getpid()}')
	// Mark this temporary vlib module as test data, not a library inventory entry.
	name := 'testdata_cache_embed_${os.getpid()}'
	module_root := os.join_path(@VEXEROOT, 'vlib', name)
	os.mkdir_all(root)!
	os.mkdir_all(module_root)!
	defer {
		os.rmdir_all(module_root) or {}
		os.rmdir_all(root) or {}
	}
	resource := os.join_path(module_root, 'payload.txt')
	os.write_file(resource, 'first')!
	os.write_file(os.join_path(module_root, 'source.v'), 'module ${name}\npub fn value() string { return \$embed_file("payload.txt").to_string() }\n')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import ${name}\nfn main() { println(${name}.value()) }\n')!
	binary := os.join_path(root, 'program')
	args := ['env', 'V3CACHE=${os.join_path(root, 'cache')}', @VEXE, '-cc', 'cc',
		'-no-retry-compilation', '-show-timings', '-o', binary, source]
	cold := os.exec(args)
	assert cold.exit_code == 0, cold.output
	warm := os.exec(args)
	assert warm.exit_code == 0 && warm.output.contains('monomorphize (cached)'), warm.output
	first := os.exec([binary])
	assert first.exit_code == 0 && first.output.trim_space() == 'first', first.output
	manifest := os.join_path(root, 'inputs.txt')
	dependencies := os.exec([...args[..args.len - 1], '-print-watched-files', '-dump-files', manifest,
		source])
	assert dependencies.exit_code == 0, dependencies.output
	assert os.real_path(resource) in dependencies.output.split_into_lines(), dependencies.output
	assert os.real_path(resource) in os.read_file(manifest)!.split_into_lines()
	os.write_file(resource, 'other')!
	changed := os.exec(args)
	assert changed.exit_code == 0, changed.output
	other := os.exec([binary])
	assert other.exit_code == 0 && other.output.trim_space() == 'other', other.output
	os.rm(resource)!
	missing := os.exec(args)
	assert missing.exit_code == 0, missing.output
	// A missing embedded file preserves its existing runtime error, rather than
	// restoring the earlier cached payload.
	missing_run := os.exec([binary])
	assert missing_run.exit_code != 0 && missing_run.output.contains('do not exist'), missing_run.output
}

fn test_unowned_native_state_uses_conservative_cache_fallback() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'unowned_native_cache_${os.getpid()}')
	// Mark this temporary vlib module as test data, not a library inventory entry.
	name := 'testdata_unowned_native_${os.getpid()}'
	module_root := os.join_path(@VEXEROOT, 'vlib', name)
	os.mkdir_all(root)!
	os.mkdir_all(module_root)!
	defer {
		os.rmdir_all(module_root) or {}
		os.rmdir_all(root) or {}
	}
	header := os.join_path(module_root, 'state.h')
	os.write_file(header, '#ifndef V_UNOWNED_NATIVE_STATE\n#define V_UNOWNED_NATIVE_STATE\nstatic int native_state;\nstatic inline int unowned_native_value(void) { return ++native_state; }\n#endif\n')!
	os.write_file(os.join_path(module_root, 'source.c.v'), 'module ${name}\n#include "${header}"\nfn C.unowned_native_value() int\npub fn value() int { return C.unowned_native_value() }\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'module main\nimport ${name}\n#include "${header}"\nfn C.unowned_native_value() int\nfn main() { println(${name}.value()); println(C.unowned_native_value()) }\n')!
	binary := os.join_path(root, 'program')
	args := ['env', 'V3CACHE=${os.join_path(root, 'cache')}', 'V3_CACHE_TRACE=1', @VEXE, '-cc',
		'cc', '-no-retry-compilation', '-show-timings', '-o', binary, source]
	for _ in 0 .. 2 {
		build := os.exec(args)
		assert build.exit_code == 0, build.output
		assert build.output.contains('external C inputs cannot be assigned'), build.output
		assert !build.output.contains('monomorphize (cached)'), build.output
		run := os.exec([binary])
		assert run.exit_code == 0 && run.output.trim_space() == '1\n2', run.output
	}
	// Both V callers share the header's state in one C translation unit. A
	// header-only edit must refresh that state without changing either caller.
	os.write_file(header, '#ifndef V_UNOWNED_NATIVE_STATE\n#define V_UNOWNED_NATIVE_STATE\nstatic int native_state = 40;\nstatic inline int unowned_native_value(void) { return ++native_state; }\n#endif\n')!
	changed := os.exec(args)
	assert changed.exit_code == 0, changed.output
	assert changed.output.contains('external C inputs cannot be assigned'), changed.output
	assert !changed.output.contains('monomorphize (cached)'), changed.output
	run := os.exec([binary])
	assert run.exit_code == 0 && run.output.trim_space() == '41\n42', run.output
}
