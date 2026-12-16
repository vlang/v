import os

fn pgo_test_run(root string, tool string, extra []string, fail bool, jobs string, flags string, mode ...string) os.Result {
	return os.exec(['env', '-u', 'CC', 'VFLAGS=${flags}', 'VOSARGS=', 'VJOBS=${jobs}',
		'LLVM_PROFILE_FILE=${root}/caller.profraw', 'PATH=${root}/bin:${os.getenv('PATH')}',
		'VEXE=${root}/v', 'VSELF_PGO_TEST_TRAINER=${root}/trainer',
		'VSELF_PGO_TEST_RESULT=${root}/result_source', 'VSELF_PGO_TEST_LOG=${root}/calls',
		'VSELF_PGO_TEST_FAIL=${int(fail)}', tool, 'self', ...mode, '-prod', '-cc', '${root}/bin/clang',
		'-o', '${root}/result', ...extra])
}

fn test_production_self_build_profiles_cold_serial_and_parallel_work_and_falls_back() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vself pgo_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'bin'))!
	os.mkdir_all(os.join_path(root, 'thirdparty', 'tcc'))!
	defer { os.rmdir_all(root) or {} }
	// An old workspace must not be removed when a new self-build starts.
	os.mkdir(os.join_path(root, '.vself_pgo'))!
	os.write_file(os.join_path(root, '.vself_pgo', 'keep'), 'keep')!
	caller_profile := os.join_path(root, 'caller.profraw')
	os.write_file(caller_profile, 'caller profile')!
	scripts := {
		'v':                      r'#!/bin/sh
printf "BUILD %s\n" "$*" >> "$VSELF_PGO_TEST_LOG"
previous=
output=
for argument in "$@"; do
    if [ "$previous" = "-o" ]; then output="$argument"; fi
    previous="$argument"
done
if [ -z "$output" ]; then exit 2; fi
case "$*" in
    *-fprofile-generate=*) cp "$VSELF_PGO_TEST_TRAINER" "$output" ;;
    *) cp "$VSELF_PGO_TEST_RESULT" "$output" ;;
esac
chmod 755 "$output"
'
		'trainer':                r'#!/bin/sh
printf "TRAIN jobs=%s args=%s\n" "$VJOBS" "$*" >> "$VSELF_PGO_TEST_LOG"
if [ -n "${VFLAGS-}" ] || [ -n "${VEXE-}" ]; then exit 3; fi
if [ -n "${LLVM_PROFILE_FILE-}" ]; then exit 6; fi
if [ "$VSELF_PGO_TEST_FAIL" = "1" ]; then exit 5; fi
pair=c
case "$*" in
    *"-b fastc "*) pair=fastc; if [ "${VSELF_PGO_TEST_FAIL_FASTC-}" = "1" ]; then exit 7; fi ;;
esac
# The VJOBS=1 run of a pair must run beside the parallel one.
if [ "$VJOBS" = "1" ]; then
    : > "$(dirname "$0")/serial-$pair-started"
else
    case "$*" in
        *-no-parallel*) ;;
        *)
            tries=0
            while [ ! -e "$(dirname "$0")/serial-$pair-started" ]; do
                tries=$((tries + 1))
                if [ $tries -gt 600 ]; then exit 8; fi
                sleep 0.05
            done
            ;;
    esac
fi
printf "profile\n" > "$(dirname "$0")/profile/training-$pair-$VJOBS.profraw"
'
		'bin/clang':              '#!/bin/sh\nprintf "clang version mock\\n"\n'
		'bin/cc':                 '#!/bin/sh\nprintf "Apple clang version mock\\n"\n'
		'bin/gcc':                '#!/bin/sh\nprintf "gcc (GCC) mock\\n"\n'
		'bin/llvm-profdata':      r'#!/bin/sh
printf "MERGE %s\n" "$*" >> "$VSELF_PGO_TEST_LOG"
for argument in "$@"; do
    case "$argument" in
        -output=*) printf "merged\n" > "${argument#-output=}" ;;
    esac
done
'
		'result_source':          '#!/bin/sh\nexit 0\n'
		'thirdparty/tcc/tcc.exe': '#!/bin/sh\nexit 0\n'
	}
	for name, source in scripts {
		path := os.join_path(root, name)
		os.write_file(path, source)!
		os.chmod(path, 0o755)!
	}
	tool := os.join_path(root, 'vself')
	build := os.exec([@VEXE, '-nocache', '-o', tool,
		os.join_path(os.dir(@VEXE), 'cmd', 'tools', 'vself.v')])
	assert build.exit_code == 0, build.output

	result := pgo_test_run(root, tool, ['-compile-backend', 'fastc'], false, '2', '')
	assert result.exit_code == 0, result.output
	calls := os.read_file(os.join_path(root, 'calls'))!
	lines := calls.split_into_lines()
	assert lines.filter(it.starts_with('BUILD ')).len == 2, calls
	assert calls.contains('-fprofile-generate='), calls
	assert calls.contains('-fprofile-use='), calls
	assert calls.contains("-cflags '-fprofile-generate=${root}/.vself_pgo_"), calls
	assert calls.contains("-cflags '-fprofile-use=${root}/.vself_pgo_"), calls
	build_calls := lines.filter(it.starts_with('BUILD '))
	assert build_calls[0].contains('-fprofile-update=atomic'), calls
	assert !build_calls[1].contains('-fprofile-update=atomic'), calls
	assert build_calls[0].contains('-cflags -fno-lto '), calls
	assert !build_calls[1].contains('-fno-lto'), calls
	assert build_calls[0].contains('-cflags -O1 '), calls
	assert !build_calls[1].contains('-O1'), calls
	assert lines.filter(it.starts_with('TRAIN ')).len == 4, calls
	assert lines.filter(it.starts_with('TRAIN ') && it.contains('-b fastc ')).len == 2, calls
	for jobs in ['1', '2'] {
		job_training := lines.filter(it.starts_with('TRAIN jobs=${jobs} '))
		// Runs that execute at the same time write different outputs.
		serial := if jobs == '1' { 'serial_' } else { '' }
		assert job_training.len == 2, calls
		assert job_training.filter(it.contains('-b fastc ')
			&& it.contains('/cmd_v_fastc_${serial}training.c ')).len == 1, calls
		assert job_training.filter(!it.contains('-b fastc ')
			&& it.contains('/cmd_v_${serial}training.c ')).len == 1, calls
	}
	for training in lines.filter(it.starts_with('TRAIN ')) {
		assert !training.contains('-prod '), training
		assert !training.contains('-cc '), training
		assert training.ends_with(' cmd/v'), training
	}
	assert calls.contains('TRAIN jobs=2 args=-nocache '), calls
	assert calls.contains('TRAIN jobs=1 args=-nocache '), calls
	assert calls.contains('-building-v '), calls
	assert calls.contains('-compile-backend fastc '), calls
	assert lines.filter(it.starts_with('MERGE ')).len == 1, calls
	assert os.is_executable(os.join_path(root, 'result'))
	assert os.read_file(os.join_path(root, '.vself_pgo', 'keep'))! == 'keep'
	assert os.ls(root)!.filter(it.starts_with('.vself_pgo_')).len == 0
	assert os.read_file(caller_profile)! == 'caller profile'

	// Direct standalone builds train only the selected source and leave the
	// caller's primary compiler and backend selection alone.
	for fail in [false, true] {
		os.write_file(os.join_path(root, 'calls'), '')!
		standalone := pgo_test_run(root, tool, ['-gc', 'none', '-prealloc'], fail, '2', '',
			'-v3-internal-standalone-pgo')
		assert (standalone.exit_code != 0) == fail, standalone.output
		log := os.read_file(os.join_path(root, 'calls'))!
		steps := log.split_into_lines().filter(it.starts_with('TRAIN ') || it.starts_with('BUILD '))
		assert steps.filter(it.starts_with('TRAIN ')).len == 2, log
		assert steps.all(it.ends_with(' ${root}/vlib/v/v.v')), log
		assert !log.contains('fastc'), log
		assert log.contains('-fprofile-use=') == !fail, log
		assert os.ls(root)!.filter(it.starts_with('.vself_pgo_')).len == 0
	}

	// An LLVM utility in PATH can belong to an older, incompatible compiler.
	// Both an explicit compiler path and its symlink must select the sibling tool.
	compiler_dir := os.join_path(root, 'compiler')
	os.mkdir(compiler_dir)!
	os.cp(os.join_path(root, 'bin', 'clang'), os.join_path(compiler_dir, 'clang'))!
	os.chmod(os.join_path(compiler_dir, 'clang'), 0o755)!
	os.mv(os.join_path(root, 'bin', 'llvm-profdata'), os.join_path(compiler_dir, 'llvm-profdata'))!
	os.write_file(os.join_path(root, 'bin', 'llvm-profdata'), '#!/bin/sh\nexit 55\n')!
	os.chmod(os.join_path(root, 'bin', 'llvm-profdata'), 0o755)!
	compiler_link := os.join_path(root, 'bin', 'clang-linked')
	os.symlink(os.join_path(compiler_dir, 'clang'), compiler_link)!
	compiler_launcher := os.join_path(root, 'bin', 'clang-launcher')
	os.write_file(compiler_launcher, '#!/bin/sh\nprintf "%s\\n" "clang version mock" ' +
		os.quoted_path('InstalledDir: ${compiler_dir}') + '\n')!
	os.chmod(compiler_launcher, 0o755)!
	for compiler in [os.join_path(compiler_dir, 'clang'), compiler_link, compiler_launcher] {
		for options in [['-cc', compiler], ['-cc=${compiler}']] {
			os.write_file(os.join_path(root, 'calls'), '')!
			selected := pgo_test_run(root, tool, options, false, '2', '')
			assert selected.exit_code == 0, selected.output
			assert !selected.output.contains('falling back'), selected.output
			selected_calls := os.read_file(os.join_path(root, 'calls'))!.split_into_lines()
			assert selected_calls.filter(it.starts_with('MERGE ')).len == 1, selected_calls.join('\n')
			assert selected_calls.filter(it.starts_with('BUILD ')).len == 2, selected_calls.join('\n')
		}
	}
	os.rm(os.join_path(root, 'bin', 'llvm-profdata'))!
	os.mv(os.join_path(compiler_dir, 'llvm-profdata'), os.join_path(root, 'bin', 'llvm-profdata'))!
	// A compiler without a sibling utility retains the PATH fallback.
	os.write_file(os.join_path(root, 'calls'), '')!
	path_fallback := pgo_test_run(root, tool, ['-cc', os.join_path(compiler_dir, 'clang')],
		false, '2', '')
	assert path_fallback.exit_code == 0, path_fallback.output
	assert !path_fallback.output.contains('falling back'), path_fallback.output

	for extra in [['-parallel-cc'], ['-no-prod-options'], ['-cflags', '-fprofile-use=external']] {
		os.write_file(os.join_path(root, 'calls'), '')!
		plain := pgo_test_run(root, tool, extra, false, '2', '')
		assert plain.exit_code == 0, plain.output
		plain_calls := os.read_file(os.join_path(root, 'calls'))!
		assert plain_calls.split_into_lines().filter(it.starts_with('BUILD ')).len == 1, plain_calls
		assert !plain_calls.contains('-fprofile-generate='), plain_calls
		assert !plain_calls.contains('TRAIN '), plain_calls
	}
	os.write_file(os.join_path(root, 'calls'), '')!
	explicit_args := ['-parallel-cc', '-profile', '-pgo', '-cflags', '-flto', '-cc', '${root}/bin/cc']
	explicit := pgo_test_run(root, tool, explicit_args, false, '2', '')
	assert explicit.exit_code == 0, explicit.output
	explicit_calls := os.read_file(os.join_path(root, 'calls'))!
	explicit_builds := explicit_calls.split_into_lines().filter(it.starts_with('BUILD '))
	assert explicit_builds.len == 2, explicit_calls
	assert explicit_builds.all(it.contains('-parallel-cc') && !it.contains(' -pgo ')), explicit_calls
	assert explicit_builds[0].contains('-cflags -flto '), explicit_calls
	assert explicit_builds[0].all_after('-cflags -flto ').contains('-cflags -fno-lto '), explicit_calls
	assert explicit_builds[0].contains('-fprofile-generate='), explicit_calls
	assert explicit_builds[1].contains('-flto') && explicit_builds[1].contains('-fprofile-use='), explicit_calls
	assert !explicit_builds[1].contains('-fno-lto'), explicit_calls
	assert explicit_calls.contains('MERGE '), explicit_calls

	os.write_file(os.join_path(root, 'calls'), '')!
	explicit_failure := pgo_test_run(root, tool, explicit_args, true, '2', '')
	assert explicit_failure.exit_code != 0, explicit_failure.output
	assert explicit_failure.output.contains('failed while generating the profiling data'), explicit_failure.output
	failure_calls := os.read_file(os.join_path(root, 'calls'))!
	assert failure_calls.split_into_lines().filter(it.starts_with('BUILD ')).len == 1, failure_calls
	assert !failure_calls.contains('MERGE '), failure_calls
	assert os.ls(root)!.filter(it.starts_with('.vself_pgo_')).len == 0

	for incompatible in [['-no-prod-options'], ['-cflags', '-fprofile-use=external'],
		['-cc', '${root}/bin/gcc'], ['-generate-c-project', '${root}/project'],
		['-o', '${root}/result.c']] {
		os.write_file(os.join_path(root, 'calls'), '')!
		rejected := pgo_test_run(root, tool, ['-pgo', ...incompatible], false, '2', '')
		assert rejected.exit_code != 0, rejected.output
		assert rejected.output.contains('v self -pgo'), rejected.output
		assert os.read_file(os.join_path(root, 'calls'))! == ''
	}

	for compiler in ['clang', 'gcc'] {
		other := if compiler == 'clang' { 'gcc' } else { 'clang' }
		flags := '-cc ' + os.quoted_path(os.join_path(root, 'bin', other))
		extra := if compiler == 'clang' { []string{} } else { ['-cc', '${root}/bin/gcc'] }
		for case_index, options in [extra,
			['-cc', '${root}/bin/gcc', '-cc', '${root}/bin/${compiler}'],
			['-cc', '${root}/bin/${other}', '-cc=${root}/bin/${compiler}'],
			['-cc=${root}/bin/${other}', '-cc', '${root}/bin/${compiler}'],
			['-profile', '-cc', '${root}/bin/${compiler}']] {
			os.write_file(os.join_path(root, 'calls'), '')!
			inherited_flags := if case_index == 0 { flags } else { '' }
			selected := pgo_test_run(root, tool, options, false, '2', inherited_flags)
			assert selected.exit_code == 0, selected.output
			selected_calls := os.read_file(os.join_path(root, 'calls'))!
			expected_builds := if compiler == 'clang' { 2 } else { 1 }
			assert selected_calls.split_into_lines().filter(it.starts_with('BUILD ')).len == expected_builds, selected_calls
			assert selected_calls.contains('TRAIN ') == (compiler == 'clang'), selected_calls
		}
	}
	os.write_file(os.join_path(root, 'calls'), '')!
	default_build := pgo_test_run(root, tool, [], false, '2', '')
	assert default_build.exit_code == 0, default_build.output
	default_calls := os.read_file(os.join_path(root, 'calls'))!
	assert default_calls.contains('-compile-backend fastc'), default_calls
	assert !default_calls.contains('-d skip_fastc'), default_calls
	assert default_calls.split_into_lines().filter(it.starts_with('TRAIN ')).len == 4, default_calls
	assert default_calls.split_into_lines().filter(it.starts_with('TRAIN ') && it.contains('-b fastc ')).len == 2, default_calls
	for extra in [([]string{}), ['-no-parallel']] {
		os.write_file(os.join_path(root, 'calls'), '')!
		serial := pgo_test_run(root, tool, extra, false, if extra.len == 0 { '1' } else { '2' }, '')
		assert serial.exit_code == 0, serial.output
		serial_calls := os.read_file(os.join_path(root, 'calls'))!
		assert serial_calls.split_into_lines().filter(it.starts_with('TRAIN ')).len == 2, serial_calls
		assert serial_calls.split_into_lines().filter(it.starts_with('TRAIN ') && it.contains('-b fastc ')).len == 1, serial_calls
	}
	for extra in [['-d', 'skip_fastc'], ['-dskip_fastc'], ['-define', 'skip_fastc=1']] {
		os.write_file(os.join_path(root, 'calls'), '')!
		excluded := pgo_test_run(root, tool, extra, false, '2', '')
		assert excluded.exit_code == 0, excluded.output
		assert !excluded.output.contains('falling back'), excluded.output
		excluded_calls := os.read_file(os.join_path(root, 'calls'))!
		assert excluded_calls.split_into_lines().filter(it.starts_with('TRAIN ')).len == 2, excluded_calls
		assert !excluded_calls.contains('-b fastc '), excluded_calls
	}
	os.write_file(os.join_path(root, 'calls'), '')!
	inherited_skip := pgo_test_run(root, tool, [], false, '2', '-d skip_fastc')
	assert inherited_skip.exit_code == 0, inherited_skip.output
	inherited_calls := os.read_file(os.join_path(root, 'calls'))!
	assert inherited_calls.split_into_lines().filter(it.starts_with('TRAIN ')).len == 2, inherited_calls
	assert !inherited_calls.contains('-b fastc '), inherited_calls
	os.setenv('VSELF_PGO_TEST_FAIL_FASTC', '1', true)
	os.write_file(os.join_path(root, 'calls'), '')!
	fastc_fallback := pgo_test_run(root, tool, ['-all-backends'], false, '2', '')
	os.unsetenv('VSELF_PGO_TEST_FAIL_FASTC')
	assert fastc_fallback.exit_code == 0, fastc_fallback.output
	assert fastc_fallback.output.contains('FastC profiling data'), fastc_fallback.output
	assert fastc_fallback.output.contains('falling back to a regular self-build'), fastc_fallback.output
	fastc_fallback_calls := os.read_file(os.join_path(root, 'calls'))!
	assert fastc_fallback_calls.split_into_lines().filter(it.starts_with('BUILD ')).len == 2, fastc_fallback_calls
	assert !fastc_fallback_calls.contains('MERGE '), fastc_fallback_calls
	assert os.ls(root)!.filter(it.starts_with('.vself_pgo_')).len == 0
	os.rm(os.join_path(root, 'thirdparty', 'tcc', 'tcc.exe'))!
	os.write_file(os.join_path(root, 'calls'), '')!
	no_tcc := pgo_test_run(root, tool, [], false, '2', '')
	assert no_tcc.exit_code == 0, no_tcc.output
	assert !no_tcc.output.contains('falling back'), no_tcc.output
	no_tcc_calls := os.read_file(os.join_path(root, 'calls'))!
	assert no_tcc_calls.split_into_lines().filter(it.starts_with('TRAIN ')).len == 2, no_tcc_calls
	assert !no_tcc_calls.contains('-b fastc '), no_tcc_calls
	os.write_file(os.join_path(root, 'calls'), '')!
	fallback := pgo_test_run(root, tool, [], true, '2', '')
	assert fallback.exit_code == 0, fallback.output
	assert fallback.output.contains('falling back to a regular self-build'), fallback.output
	fallback_calls := os.read_file(os.join_path(root, 'calls'))!
	assert fallback_calls.split_into_lines().filter(it.starts_with('BUILD ')).len == 2, fallback_calls
	assert !fallback_calls.contains('MERGE '), fallback_calls
	assert os.ls(root)!.filter(it.starts_with('.vself_pgo_')).len == 0
	assert os.read_file(caller_profile)! == 'caller profile'
}
