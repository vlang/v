import os
import freestanding_environment_matrix as matrix

fn run_environment_matrix() ! {
	$if (!linux && !macos) || (!amd64 && !arm64) {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(@VMODROOT, 'vlib/os/testdata/freestanding_environment')
	work := os.join_path(os.vtmp_dir(), 'freestanding_environment_${os.getpid()}_false')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	launcher := os.join_path(work, 'launcher')
	compiled_launcher := os.exec([clang, '-Wall', '-Wextra', '-Werror', os.join_path(root, 'launch.c'),
		'-o', launcher])
	assert compiled_launcher.exit_code == 0, compiled_launcher.output
	target := $if amd64 { 'amd64' } $else { 'arm64' }
	for production in [false, true] {
		for bare in [false, true] {
			mut flags := [@VEXE, '-nocache', '-no-retry-compilation', '-arch', target, '-gc', 'none',
				'-cc', clang]
			if production { flags << '-prod' }
			if bare {
				flags << '-freestanding'
				$if linux {
					flags << ['-ldflags', '-static']
				}
			}
			binary := os.join_path(work, 'environment_${bare}_${production}')
			mut command := flags.clone()
			command << ['-o', binary, os.join_path(root, 'main.v')]
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			if bare { matrix.assert_standalone_binary(binary)! }
			mut modes := ['startup', 'mutation', 'arena', 'clear']
			$if linux || amd64 {
				if bare { modes << 'threads' }
			}
			for mode in modes {
				ran := matrix.run_fixture([launcher, binary, mode])
				assert ran.exit_code == 0 && ran.output == 'environment ${mode} passed\n', ran.output
			}
			// Include the live V store when Process snapshots the child's environment.
			spawn_binary := os.join_path(work, 'spawn_${bare}_${production}')
			mut spawn_command := flags.clone()
			spawn_command << ['-o', spawn_binary, os.join_path(root, 'spawn/main.v')]
			spawn_built := os.exec(spawn_command)
			assert spawn_built.exit_code == 0, spawn_built.output
			if bare { matrix.assert_standalone_binary(spawn_binary)! }
			spawn_run := matrix.run_fixture([launcher, spawn_binary, 'check'])
			assert spawn_run.exit_code == 0 && spawn_run.output == 'environment spawn passed\n', spawn_run.output

			$if linux || amd64 {
				if bare {
					tracking := os.join_path(work, 'tracking_${production}')
					mut tracking_command := flags.clone()
					tracking_command << ['-d', 'track_heap', '-o', tracking,
						os.join_path(root, 'tracking/main.c.v')]
					tracking_built := os.exec(tracking_command)
					assert tracking_built.exit_code == 0, tracking_built.output
					matrix.assert_standalone_binary(tracking)!
					tracking_run := matrix.run_fixture([launcher, tracking, 'check'])
					assert tracking_run.exit_code == 0 && tracking_run.output == 'environment allocation checks passed\n', tracking_run.output
				}
			}
			$if linux {
				if bare {
					oom := os.join_path(work, 'oom_${production}')
					mut oom_command := flags.clone()
					oom_command << ['-o', oom, os.join_path(root, 'oom/main.c.v')]
					oom_built := os.exec(oom_command)
					assert oom_built.exit_code == 0, oom_built.output
					matrix.assert_standalone_binary(oom)!
					oom_run := matrix.run_fixture([launcher, oom, 'check'])
					assert oom_run.exit_code == 0 && oom_run.output == 'environment allocation failure passed\n', oom_run.output
				}
			}
		}
	}
}

fn test_freestanding_process_environment_ownership_and_mutation() ! {
	// The -autofree half of the matrix is freestanding_environment_autofree_test.v.
	run_environment_matrix()!
}

fn test_freestanding_embedded_environment_without_process_arguments() ! {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(@VMODROOT, 'vlib/os/testdata/freestanding_environment')
	work := os.join_path(os.vtmp_dir(), 'embedded_environment_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	launcher := os.join_path(work, 'launcher')
	compiled_launcher := os.exec([clang, '-Wall', '-Wextra', '-Werror', os.join_path(root, 'launch.c'),
		'-o', launcher])
	assert compiled_launcher.exit_code == 0, compiled_launcher.output
	for object in [false, true] {
		for autofree in [false, true] {
			library := os.join_path(work, if object { 'environment.o' } else { 'libenvironment.so' })
			mut command := [@VEXE, '-nocache', '-no-retry-compilation', '-freestanding', '-gc',
				'none', '-cc', clang, '-o', library]
			if autofree { command << '-autofree' }
			if object {
				command << ['-is_o', '-d', 'no_main']
			} else {
				command << '-shared'
			}
			command << os.join_path(root, 'embedded/library.v')
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			host := os.join_path(work, 'host')
			mut host_command := [clang, '-Wall', '-Wextra', '-Werror',
				os.join_path(root, 'embedded/host.c'), '-o', host]
			if object {
				host_command << ['-DENV_OBJECT', library, '-lm', '-lpthread']
			} else {
				host_command << '-ldl'
			}
			linked := os.exec(host_command)
			assert linked.exit_code == 0, linked.output
			ran := matrix.run_fixture([launcher, host, library])
			assert ran.exit_code == 0 && ran.output == 'embedded environment passed\n', ran.output
		}
	}
}
