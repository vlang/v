import os
import time

// build_with_c_debug builds `source` into `executable` with `-cg` and returns the build output.
fn build_with_c_debug(source string, executable string) string {
	result := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source])
	assert result.exit_code == 0, result.output
	return result.output
}

fn test_repeated_c_debug_builds_leave_one_directory_named_once() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("kept once") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	dir_prefix := '.${os.base(executable)}.v3cc.'
	mut outputs := []string{}
	for _ in 0 .. 3 {
		outputs << build_with_c_debug(source, executable)
	}
	dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert dirs.len == 1, 'three -cg builds left ${dirs.len} directories: ${dirs}'
	assert os.exists(os.join_path(root, dirs[0], 'src.c'))
	for output in outputs {
		assert output.count(dirs[0]) == 1, 'the build output names ${dirs[0]} ${output.count(dirs[0])} times:\n${output}'
	}
}

fn test_a_build_without_c_debug_names_no_directory_and_leaves_none() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_off_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("plain") }')!
	executable := os.join_path(root, 'program')
	result := os.exec([@VEXE, '-gc', 'none', '-nocache', '-o', executable, source])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('.v3cc.'), result.output
	assert os.ls(root)!.filter(it.contains('.v3cc.')).len == 0
}

// A program that `-cg run` builds only to run it is removed once it has run, and the build
// removes its C sources when it is done: it keeps nothing, so it names no directory. So does
// the build of a test file. With the output of a program named, the program stays, and so do
// its sources and the line that says where they are.
fn test_a_c_debug_run_that_removes_its_program_names_no_directory() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_run_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("ran here") }')!
	removed := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', 'run', source])
	assert removed.exit_code == 0, removed.output
	assert removed.output.contains('ran here'), removed.output
	assert !removed.output.contains('-cg keeps'), removed.output
	assert !removed.output.contains('.v3cc.'), removed.output
	left := os.ls(root)!
	assert left.filter(it.contains('.v3cc.')).len == 0, 'a -cg run left ${left}'
	assert left.filter(it.starts_with('main') && it != 'main.v').len == 0, 'a -cg run left ${left}'
	// The program of a test file is removed in the same way.
	test_source := os.join_path(root, 'it_test.v')
	os.write_file(test_source, 'fn test_it() {\n\tassert 1 + 1 == 2\n}\n')!
	tested := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', test_source])
	assert tested.exit_code == 0, tested.output
	assert !tested.output.contains('-cg keeps'), tested.output
	after_test := os.ls(root)!
	assert after_test.filter(it.contains('.v3cc.')).len == 0, 'a -cg build of a test file left ${after_test}'
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	kept := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, 'run', source])
	assert kept.exit_code == 0, kept.output
	assert kept.output.contains('ran here'), kept.output
	assert os.exists(executable), 'the named output of a -cg run is gone:\n${kept.output}'
	dir := '.${os.base(executable)}.v3cc.cg'
	assert os.exists(os.join_path(root, dir, 'src.c')), 'no C sources in ${dir} after a -cg run with the output named:\n${kept.output}'
	assert kept.output.count(dir) == 1, 'the build output names ${dir} ${kept.output.count(dir)} times:\n${kept.output}'
	// The line is said when the executable is in place, so before the program runs.
	said := kept.output.index('-cg keeps') or { -1 }
	ran := kept.output.last_index('ran here') or { -1 }
	assert said >= 0 && said < ran, kept.output
}

fn test_c_debug_build_preserves_unrelated_paths() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_occupied_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	dir := os.join_path(root, '.${os.base(executable)}.v3cc.cg')
	args := [@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source]
	os.write_file(dir, 'unrelated')!
	blocked := os.exec(args)
	assert blocked.exit_code != 0 && blocked.output.contains('did not start'), blocked.output
	assert os.read_file(dir)! == 'unrelated'
	assert !os.exists(dir + '.prev')
	os.rm(dir)!
	for path in [dir, dir + '.prev', dir + '.interrupted'] {
		os.mkdir(path)!
		sentinel := os.join_path(path, 'src.c')
		os.write_file(sentinel, 'unrelated')!
		result := os.exec(args)
		assert result.exit_code != 0 && result.output.contains('did not start'), result.output
		assert os.read_file(sentinel)! == 'unrelated'
		assert !os.exists(executable)
		os.rmdir_all(path)!
	}
}

fn test_a_build_refused_after_losing_the_marker_explains_how_to_retry() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_unmarked_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("original") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	dir := os.join_path(root, '.${os.base(executable)}.v3cc.cg')
	args := [@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source]
	// A first build stopped between making the directory and marking it.
	os.mkdir(dir)!
	first := os.exec(args)
	assert first.exit_code == 1 && first.output.contains('Move ${dir} aside and build again'), first.output
	assert os.ls(dir)!.len == 0
	os.rename(dir, dir + '.empty')!
	build_with_c_debug(source, executable)
	// Cleanup stopped after deleting the marker. A marked backup is no
	// proof that V owns the remaining files in the other directory.
	before := os.read_bytes(executable)!
	backup := dir + '.prev'
	os.rename(dir, backup)!
	os.mkdir(dir)!
	os.write_file(os.join_path(dir, 'src.c'), 'partial')!
	second := os.exec(args)
	assert second.exit_code == 1 && second.output.contains('Move ${dir} aside and build again'), second.output
	assert os.read_bytes(executable)! == before
	assert os.read_file(os.join_path(backup, 'src.c'))!.contains('original')
	os.rename(dir, dir + '.saved')!
	os.write_file(source, 'fn main() { println("replacement") }')!
	build_with_c_debug(source, executable)
	assert os.read_file(os.join_path(dir + '.saved', 'src.c'))! == 'partial'
	assert os.read_file(os.join_path(dir, 'src.c'))!.contains('replacement')
	assert !os.exists(backup)
}

// A `-cg` rebuild that could not give the sources back is not started. Here the name the
// directory would be set aside under is taken by a file, so the directory cannot be moved: the
// build names the obstruction and how to move it. Neither the sources nor the executable in
// place are touched. With the name free again the same rebuild goes through.
fn test_a_rebuild_that_could_not_give_the_sources_back_is_not_started_and_changes_nothing() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_refused_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("first build") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	build_with_c_debug(source, executable)
	kept := os.join_path(root, '.${os.base(executable)}.v3cc.cg')
	c_before := os.read_file(os.join_path(kept, 'src.c'))!
	assert c_before.contains('first build')
	executable_before := os.read_bytes(executable)!
	in_the_way := kept + '.prev'
	os.write_file(in_the_way, 'in the way')!
	os.write_file(source, 'fn main() { println("second build") }')!
	result := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source])
	assert result.exit_code == 1, result.output
	assert result.output.contains('did not start this build'), result.output
	assert result.output.contains('Move ${in_the_way} aside and build again'), result.output
	assert os.read_file(os.join_path(kept, 'src.c'))! == c_before, 'the C sources in place are unchanged'
	assert os.read_bytes(executable)! == executable_before, 'the executable in place is unchanged'
	assert os.read_file(in_the_way)! == 'in the way'
	assert os.ls(root)!.filter(it.contains('.v3cc.')).len == 2, os.ls(root)!.str()
	os.rm(in_the_way)!
	$if !windows {
		if os.getuid() != 0 {
			// The paths now pass the ownership checks. A read-only parent
			// still prevents the actual rename to the backup location.
			os.chmod(root, 0o555)!
			denied := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source])
			os.chmod(root, 0o755)!
			assert denied.exit_code == 1, denied.output
			assert denied.output.contains('it cannot be moved to ${in_the_way}'), denied.output
			assert os.read_bytes(executable)! == executable_before
			assert os.read_file(os.join_path(kept, 'src.c'))! == c_before
			assert !os.exists(in_the_way)
		}
	}
	build_with_c_debug(source, executable)
	assert os.read_file(os.join_path(kept, 'src.c'))!.contains('second build')
	assert os.ls(root)!.filter(it.contains('.v3cc.')) == [os.base(kept)]
}

// The executable that is in place names its C sources in its debug information. A rebuild that
// fails in the C compiler or the linker leaves that executable where it is, so it must leave
// those sources too: the same files, not the ones of the build that failed.
fn test_a_failed_rebuild_keeps_the_sources_of_the_executable_in_place() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_failed_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("first build") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	build_with_c_debug(source, executable)
	dir_prefix := '.${os.base(executable)}.v3cc.'
	first_dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert first_dirs.len == 1, first_dirs.str()
	c_source := os.join_path(root, first_dirs[0], 'src.c')
	first_c := os.read_file(c_source)!
	first_executable := os.read_bytes(executable)!
	assert first_c.contains('first build')
	// The program changes, and the link cannot succeed: the library does not exist.
	os.write_file(source, 'fn main() { println("second build") }')!
	failed := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-ldflags',
		'-lv3_c_debug_dir_test_no_such_library', '-o', executable, source])
	assert failed.exit_code != 0, 'the build with a missing library succeeded:\n${failed.output}'
	assert os.read_bytes(executable)! == first_executable, 'a failed build changed the executable'
	after_failure := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_failure == first_dirs, 'after the failed build: ${after_failure}'
	assert os.exists(c_source), 'the failed build removed ${c_source}:\n${failed.output}'
	assert os.read_file(c_source)! == first_c, 'the sources are no longer the ones of the executable in place'
	assert os.exec([executable]).output.trim_space() == 'first build'
	// A build that succeeds replaces both, and leaves one directory again.
	build_with_c_debug(source, executable)
	after_success := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_success == first_dirs, 'after the build that succeeded: ${after_success}'
	assert os.read_file(c_source)!.contains('second build')
	assert os.exec([executable]).output.trim_space() == 'second build'
}

// A rebuild can fail after the new directory is made and before any C is compiled: an instance
// of a generic function that does not check ends the build there. The executable in place and
// its sources must be the same files after that failure too, at the same paths.
fn test_a_rebuild_that_fails_a_generic_instance_check_keeps_the_sources_too() {
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_instance_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("first build") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	build_with_c_debug(source, executable)
	dir_prefix := '.${os.base(executable)}.v3cc.'
	first_dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert first_dirs.len == 1, first_dirs.str()
	c_source := os.join_path(root, first_dirs[0], 'src.c')
	first_c := os.read_file(c_source)!
	first_executable := os.read_bytes(executable)!
	// `is_set[int]` returns an int as a bool: its instance is refused.
	os.write_file(source, 'fn is_set[T](x T) bool {\n\treturn x\n}\n\nfn main() {\n\tprintln(is_set(1))\n}\n')!
	// That this build takes its directory before it ends for the instance is seen with the name
	// the directory is set aside under taken by a file: the build is then refused for its
	// directory, and not ended for the instance.
	in_the_way := os.join_path(root, first_dirs[0] + '.prev')
	os.write_file(in_the_way, 'in the way')!
	refused := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source])
	assert refused.exit_code == 1, refused.output
	assert refused.output.contains('did not start this build'), 'the build ended for the instance before it took its directory:\n${refused.output}'
	os.rm(in_the_way)!
	failed := os.exec([@VEXE, '-cg', '-gc', 'none', '-nocache', '-o', executable, source])
	assert failed.exit_code != 0, 'the build of a generic instance that does not check succeeded:\n${failed.output}'
	assert !failed.output.contains('did not start this build'), failed.output
	// a build that failed kept nothing of its own, and does not say that it keeps
	assert !failed.output.contains('-cg keeps'), failed.output
	assert os.read_bytes(executable)! == first_executable, 'a failed build changed the executable'
	after_failure := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_failure == first_dirs, 'after the failed build: ${after_failure}'
	assert os.exists(c_source), 'the failed build removed ${c_source}:\n${failed.output}'
	assert os.read_file(c_source)! == first_c, 'the sources are no longer the ones of the executable in place'
	assert os.exec([executable]).output.trim_space() == 'first build'
}

// A C compiler that stops when it is run in the build directory of a `-cg` build (the compiler
// runs it there, on `src.c`), and says so: the build is then interrupted at a known place,
// after the old directory was set aside.
const pausing_gcc_script = '#!/bin/sh
if [ -f "\$C_DEBUG_DIR_TEST_PAUSE" ]; then
	case "\$PWD" in
	*.v3cc.cg)
		echo paused > "\$C_DEBUG_DIR_TEST_PAUSE.started"
		sleep 600
		;;
	esac
fi
exec "\$C_DEBUG_DIR_TEST_GCC" "\$@"
'

// Ctrl-C during a rebuild ends the compiler without running its exit handlers. The executable
// in place is the old one then, so its C sources must be the old ones too, at the same path,
// as soon as the compiler is gone, and the compiler must have ended by that signal. The build
// runs in a process group of its own, as a command in a terminal does, and the interrupt goes
// to that group, as Ctrl-C does.
fn test_an_interrupted_rebuild_keeps_the_sources_of_the_executable_in_place() {
	interrupts_a_rebuild_in_a_c_compiler('interrupted', pausing_gcc_script)!
}

// A C compiler that stops when it is run anywhere else than in the build directory: the build
// runs it so for the C objects that modules bring along (`#flag ... .o`), before it compiles
// the program.
const pausing_c_object_gcc_script = '#!/bin/sh
if [ -f "\$C_DEBUG_DIR_TEST_PAUSE" ]; then
	case "\$PWD" in
	*.v3cc.cg) ;;
	*)
		echo paused > "\$C_DEBUG_DIR_TEST_PAUSE.started"
		sleep 600
		;;
	esac
fi
exec "\$C_DEBUG_DIR_TEST_GCC" "\$@"
'

// A version probe can precede the object compilation. An interrupt that
// ends the probe must not start a second probe or the object compiler.
fn test_an_interrupt_during_the_c_compiler_version_probe() {
	$if linux {
		interrupts_a_rebuild_in_a_c_compiler('interrupted_version', pausing_c_object_gcc_script)!
		interrupts_a_rebuild_in_a_c_compiler('interrupted_local_version', pausing_c_object_gcc_script)!
	}
}

// The same interrupt while the C compiler makes such an object. The interrupt ends that C
// compiler too, and the build must not take its end for a failure of the program: it says
// nothing, and ends by the signal with the sources in place. (Linux: there `builtin` brings
// such an object along in every build.)
fn test_an_interrupt_while_a_c_object_of_a_module_is_made_is_not_reported_as_a_failure() {
	$if linux {
		// Let compiler identification finish so this tests the actual object build.
		script := pausing_c_object_gcc_script.replace('#!/bin/sh', '#!/bin/sh
case "\$1" in
	--version|-v) exec "\$C_DEBUG_DIR_TEST_GCC" "\$@" ;;
esac')
		interrupts_a_rebuild_in_a_c_compiler('interrupted_c_object', script)!
	}
}

// interrupts_a_rebuild_in_a_c_compiler builds a program with `-cg`, builds it again with a C
// compiler that stops where `gcc_script` says, interrupts the group of that build there, and
// asks what the two tests above describe.
fn interrupts_a_rebuild_in_a_c_compiler(name string, gcc_script string) ! {
	$if windows {
		return
	}
	real_gcc := os.find_abs_path_of_executable('gcc') or {
		eprintln('skipping: no gcc')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_${name}_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'cc'))!
	defer { os.rmdir_all(root) or {} }
	gcc := os.join_path(root, 'cc', 'gcc')
	os.write_file(gcc, gcc_script)!
	os.chmod(gcc, 0o755)!
	pause := os.join_path(root, 'pause')
	os.setenv('C_DEBUG_DIR_TEST_PAUSE', pause, true)
	os.setenv('C_DEBUG_DIR_TEST_GCC', real_gcc, true)
	defer {
		os.unsetenv('C_DEBUG_DIR_TEST_PAUSE')
		os.unsetenv('C_DEBUG_DIR_TEST_GCC')
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("first build") }')!
	executable := os.join_path(root, 'program')
	build_args := ['-cg', '-cc', gcc, '-gc', 'none', '-nocache', '-o', executable, source]
	mut first_args := [@VEXE]
	first_args << build_args
	first := os.exec(first_args)
	assert first.exit_code == 0, first.output
	dir_prefix := '.${os.base(executable)}.v3cc.'
	first_dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert first_dirs.len == 1, first_dirs.str()
	c_source := os.join_path(root, first_dirs[0], 'src.c')
	first_c := os.read_file(c_source)!
	first_executable := os.read_bytes(executable)!
	assert first_c.contains('first build')
	// The second build stops in the C compiler.
	os.write_file(source, 'fn main() { println("second build") }')!
	os.write_file(pause, 'pause')!
	mut build := os.new_process(@VEXE)
	if name == 'interrupted_local_version' {
		build.set_work_folder(os.dir(gcc))
		build.set_args(['-cg', '-cc', 'gcc', '-gc', 'none', '-nocache', '-o', executable, source])
	} else {
		build.set_args(build_args)
	}
	build.use_pgroup = true
	build.set_redirect_stdio()
	build.run()
	defer {
		build.signal_pgkill()
		build.close()
	}
	mut paused := false
	for _ in 0 .. 1800 {
		if os.exists(pause + '.started') {
			paused = true
			break
		}
		if !build.is_alive() {
			break
		}
		time.sleep(100 * time.millisecond)
	}
	assert paused, 'the second build did not reach the C compiler: ${build.stdout_slurp()} ${build.stderr_slurp()}'
	// the build is past the point where it sets the old directory aside, and writes a new one
	assert os.is_dir(os.join_path(root, first_dirs[0] + '.prev'))
	interrupt := os.exec(['/bin/kill', '-INT', '--', '-${build.pid}'])
	assert interrupt.exit_code == 0, interrupt.output
	mut gone := false
	for _ in 0 .. 100 {
		if !build.is_alive() {
			gone = true
			break
		}
		time.sleep(100 * time.millisecond)
	}
	assert gone, 'the compiler was still there ten seconds after its interrupt'
	assert build.code == 128 + int(os.Signal.int), 'the compiler did not end by its interrupt (${build.code})'
	said := build.stdout_slurp() + build.stderr_slurp()
	assert !said.contains('compilation') && !said.contains('failed to build'), 'the build reported the end of the C compiler that its own interrupt ended:\n${said}'
	// immediately after the compiler is gone
	assert os.read_bytes(executable)! == first_executable, 'an interrupted build changed the executable'
	assert os.exists(c_source), 'the interrupted build left no ${c_source}'
	assert os.read_file(c_source)! == first_c, 'the sources are no longer the ones of the executable in place'
	assert os.exec([executable]).output.trim_space() == 'first build'
	// Nothing is set aside any more, and nothing is left beside the directory: the build
	// gave it back before it ended.
	after_interrupt := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_interrupt == first_dirs, 'after the interrupted build: ${after_interrupt}'
	// The next build leaves one directory again.
	os.rm(pause)!
	second := os.exec(first_args)
	assert second.exit_code == 0, second.output
	after_success := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_success == first_dirs, 'after the build that succeeded: ${after_success}'
	assert os.read_file(c_source)!.contains('second build')
	assert os.exec([executable]).output.trim_space() == 'second build'
}

// A rename() that, when it has put the new executable in place, says so and waits until it is
// released: the build is then interrupted at a known place, between its executable and what
// it does next with the directory it had set aside. It changes no result.
const holding_rename_source = '#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

int rename(const char *from, const char *to) {
	int (*real_rename)(const char *, const char *) = dlsym(RTLD_NEXT, "rename");
	int result = real_rename(from, to);
	const char *published = getenv("C_DEBUG_DIR_TEST_PUBLISHED");
	const char *hold = getenv("C_DEBUG_DIR_TEST_HOLD");
	if (result == 0 && published && hold && strcmp(to, published) == 0) {
		char path[4096];
		snprintf(path, sizeof(path), "%s.started", hold);
		FILE *started = fopen(path, "w");
		if (started) {
			fputs("held", started);
			fclose(started);
		}
		snprintf(path, sizeof(path), "%s.release", hold);
		for (int i = 0; i < 30000 && access(path, F_OK) != 0; i++) {
			struct timespec pause = {0, 20000000};
			nanosleep(&pause, 0);
		}
	}
	return result;
}
'

// Ctrl-C can also arrive when the new executable is in place and the build has not yet let go
// of the directory it set aside. The executable is the new one then, so the sources at its
// path must be the new ones: nothing may be given back any more.
fn test_an_interrupt_after_the_executable_is_in_place_keeps_the_new_sources() {
	$if !linux {
		return
	}
	real_gcc := os.find_abs_path_of_executable('gcc') or {
		eprintln('skipping: no gcc')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_published_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	shim_source := os.join_path(root, 'holding_rename.c')
	shim := os.join_path(root, 'holding_rename.so')
	os.write_file(shim_source, holding_rename_source)!
	shim_build := os.exec([real_gcc, '-shared', '-fPIC', '-o', shim, shim_source, '-ldl'])
	assert shim_build.exit_code == 0, shim_build.output
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("first build") }')!
	executable := os.join_path(root, 'program')
	build_args := ['-cg', '-cc', real_gcc, '-gc', 'none', '-nocache', '-o', executable, source]
	mut first_args := [@VEXE]
	first_args << build_args
	first := os.exec(first_args)
	assert first.exit_code == 0, first.output
	dir_prefix := '.${os.base(executable)}.v3cc.'
	first_dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert first_dirs.len == 1, first_dirs.str()
	c_source := os.join_path(root, first_dirs[0], 'src.c')
	assert os.read_file(c_source)!.contains('first build')
	// The second build is held when its executable is in place.
	os.write_file(source, 'fn main() { println("second build") }')!
	hold := os.join_path(root, 'hold')
	os.setenv('C_DEBUG_DIR_TEST_PUBLISHED', executable, true)
	os.setenv('C_DEBUG_DIR_TEST_HOLD', hold, true)
	os.setenv('LD_PRELOAD', shim, true)
	mut build := os.new_process(@VEXE)
	build.set_args(build_args)
	build.use_pgroup = true
	build.set_redirect_stdio()
	build.run()
	os.unsetenv('LD_PRELOAD')
	os.unsetenv('C_DEBUG_DIR_TEST_PUBLISHED')
	os.unsetenv('C_DEBUG_DIR_TEST_HOLD')
	defer {
		os.write_file(hold + '.release', 'go') or {}
		build.signal_pgkill()
		build.close()
	}
	mut held := false
	for _ in 0 .. 1800 {
		if os.exists(hold + '.started') {
			held = true
			break
		}
		if !build.is_alive() {
			break
		}
		time.sleep(100 * time.millisecond)
	}
	assert held, 'the second build did not put its executable in place: ${build.stdout_slurp()} ${build.stderr_slurp()}'
	assert os.exec([executable]).output.trim_space() == 'second build'
	interrupt := os.exec(['/bin/kill', '-INT', '--', '-${build.pid}'])
	assert interrupt.exit_code == 0, interrupt.output
	// the interrupt has arrived while the build is held; now the build goes on
	time.sleep(300 * time.millisecond)
	os.write_file(hold + '.release', 'go')!
	mut gone := false
	for _ in 0 .. 100 {
		if !build.is_alive() {
			gone = true
			break
		}
		time.sleep(100 * time.millisecond)
	}
	assert gone, 'the compiler was still there ten seconds after its interrupt'
	// immediately after the compiler is gone: the new executable, and its own sources
	assert os.exec([executable]).output.trim_space() == 'second build'
	assert os.exists(c_source), 'the interrupted build left no ${c_source}'
	assert os.read_file(c_source)!.contains('second build'), 'the sources at the path of the new executable are not its own'
	interrupted_dir := first_dirs[0] + '.interrupted'
	after_interrupt := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_interrupt.filter(it != interrupted_dir) == first_dirs, 'after the interrupted build: ${after_interrupt}'
	// The next build leaves one directory again.
	third := os.exec(first_args)
	assert third.exit_code == 0, third.output
	after_success := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_success == first_dirs, 'after the build that succeeded: ${after_success}'
}

// A C compiler that waits, when it is run in the build directory of a `-cg` build, for as long
// as a file is there, and says that it has started. Then it compiles.
const waiting_gcc_script = '#!/bin/sh
case "\$PWD" in
*.v3cc.cg)
	if [ -f "\$C_DEBUG_DIR_TEST_PAUSE" ]; then
		echo waiting > "\$C_DEBUG_DIR_TEST_PAUSE.started"
		while [ -f "\$C_DEBUG_DIR_TEST_PAUSE" ]; do
			sleep 0.1
		done
	fi
	;;
esac
exec "\$C_DEBUG_DIR_TEST_GCC" "\$@"
'

// A signal can also be sent to the compiler alone (`kill <pid>`): the C compiler it has started
// goes on then, and the signal is delivered to whichever thread of the compiler does not block
// it. The handler does not know that the build has stopped writing, so it gives nothing back:
// the old sources stay set aside until the C compiler is over. Then the build gives them back
// itself and ends by the signal, and nothing is published, although the C compiler succeeded.
fn test_an_interrupt_of_the_compiler_alone_is_answered_when_the_c_compiler_is_over() {
	$if windows {
		return
	}
	real_gcc := os.find_abs_path_of_executable('gcc') or {
		eprintln('skipping: no gcc')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_debug_dir_alone_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'cc'))!
	defer { os.rmdir_all(root) or {} }
	gcc := os.join_path(root, 'cc', 'gcc')
	os.write_file(gcc, waiting_gcc_script)!
	os.chmod(gcc, 0o755)!
	pause := os.join_path(root, 'pause')
	os.setenv('C_DEBUG_DIR_TEST_PAUSE', pause, true)
	os.setenv('C_DEBUG_DIR_TEST_GCC', real_gcc, true)
	defer {
		os.unsetenv('C_DEBUG_DIR_TEST_PAUSE')
		os.unsetenv('C_DEBUG_DIR_TEST_GCC')
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("first build") }')!
	executable := os.join_path(root, 'program')
	build_args := ['-cg', '-cc', gcc, '-gc', 'none', '-nocache', '-o', executable, source]
	mut first_args := [@VEXE]
	first_args << build_args
	first := os.exec(first_args)
	assert first.exit_code == 0, first.output
	dir_prefix := '.${os.base(executable)}.v3cc.'
	first_dirs := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert first_dirs.len == 1, first_dirs.str()
	c_source := os.join_path(root, first_dirs[0], 'src.c')
	set_aside := os.join_path(root, first_dirs[0] + '.prev')
	first_c := os.read_file(c_source)!
	first_executable := os.read_bytes(executable)!
	assert first_c.contains('first build')
	// The second build waits in the C compiler.
	os.write_file(source, 'fn main() { println("second build") }')!
	os.write_file(pause, 'pause')!
	mut build := os.new_process(@VEXE)
	build.set_args(build_args)
	build.use_pgroup = true
	build.set_redirect_stdio()
	build.run()
	defer {
		os.rm(pause) or {}
		build.signal_pgkill()
		build.close()
	}
	mut waiting := false
	for _ in 0 .. 1800 {
		if os.exists(pause + '.started') {
			waiting = true
			break
		}
		if !build.is_alive() {
			break
		}
		time.sleep(100 * time.millisecond)
	}
	assert waiting, 'the second build did not reach the C compiler: ${build.stdout_slurp()} ${build.stderr_slurp()}'
	assert os.read_file(os.join_path(set_aside, 'src.c'))! == first_c
	// Another process must not take the live build for an interrupted one.
	competing := os.exec([@VEXE, '-cg', '-cc', real_gcc, '-gc', 'none', '-nocache', '-o', executable,
		source])
	assert competing.exit_code != 0 && competing.output.contains('cannot lock'), competing.output
	assert os.read_bytes(executable)! == first_executable
	assert os.read_file(os.join_path(set_aside, 'src.c'))! == first_c
	assert os.read_file(c_source)!.contains('second build')
	// Different outputs in the same directory may still build independently.
	other := os.join_path(root, 'other')
	build_with_c_debug(source, other)
	assert os.exec([other]).output.trim_space() == 'second build'
	// the compiler alone, not its process group: the C compiler goes on
	interrupt := os.exec(['/bin/kill', '-INT', '${build.pid}'])
	assert interrupt.exit_code == 0, interrupt.output
	for _ in 0 .. 10 {
		time.sleep(100 * time.millisecond)
		assert build.is_alive(), 'the compiler ended while the C compiler it had started was still running'
		still_set_aside := os.read_file(os.join_path(set_aside, 'src.c')) or { '<given back>' }
		assert still_set_aside == first_c, 'the old sources were given back while the build could still write'
	}
	assert os.read_file(c_source)!.contains('second build'), 'the directory in place is the one the build writes into'
	// the C compiler goes on, and succeeds; the build gives back and ends by the signal
	os.rm(pause)!
	mut gone := false
	for _ in 0 .. 1200 {
		if !build.is_alive() {
			gone = true
			break
		}
		time.sleep(100 * time.millisecond)
	}
	assert gone, 'the compiler was still there two minutes after the C compiler was let go'
	assert build.code == 128 + int(os.Signal.int), 'the compiler did not end by its interrupt (${build.code}): ${build.stdout_slurp()} ${build.stderr_slurp()}'
	assert os.read_bytes(executable)! == first_executable, 'a build that was interrupted put its executable in place'
	assert os.read_file(c_source)! == first_c, 'the sources are no longer the ones of the executable in place'
	assert os.exec([executable]).output.trim_space() == 'first build'
	after_interrupt := os.ls(root)!.filter(it.starts_with(dir_prefix))
	assert after_interrupt == first_dirs, 'after the interrupted build: ${after_interrupt}'
	// The next build succeeds, and leaves one directory.
	second := os.exec(first_args)
	assert second.exit_code == 0, second.output
	assert os.ls(root)!.filter(it.starts_with(dir_prefix)) == first_dirs
	assert os.exec([executable]).output.trim_space() == 'second build'
}
