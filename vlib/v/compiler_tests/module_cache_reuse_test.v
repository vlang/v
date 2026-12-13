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
