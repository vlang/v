import os
import time

fn wait_for_watch_marker(mut process os.Process, path string, expected string) bool {
	sw := time.new_stopwatch()
	for sw.elapsed() < 2 * time.minute && process.is_alive() {
		if (os.read_file(path) or { '' }) == expected {
			return true
		}
		time.sleep(100 * time.millisecond)
	}
	return false
}

fn watch_edit(kind string) ! {
	root := os.join_path(os.vtmp_dir(), 'watch_edit_${os.getpid()}_${kind}')
	project := os.join_path(root, 'project')
	dep := os.join_path(project, 'dep')
	os.mkdir_all(dep)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }")!
	main := os.join_path(project, 'main.v')
	feature := os.join_path(project, 'feature.v')
	module_file := os.join_path(dep, 'dep.v')
	marker := os.join_path(root, 'marker')
	source := "module main\nimport os\nfn main() { os.write_file(os.args[1], 'first')! }\n"
	os.write_file(main, source)!
	if kind == 'same_second' {
		// Keep both saves within the checksum window even on slow builders.
		recent := time.now().unix() + 120
		os.utime(main, recent, recent)!
	}
	if kind == 'symlink' {
		target := os.join_path(project, 'feature.vv')
		os.write_file(target, 'module main\n')!
		os.symlink(target, feature)!
	} else if kind == 'veb' {
		os.write_file(feature, 'module main\nimport veb\npub struct Context { veb.Context }\n')!
		os.write_file(os.join_path(project, 'data.custom'), 'before')!
	} else {
		os.write_file(feature, 'module main\n')!
	}
	os.write_file(module_file, "module dep\npub fn value() string { return 'added' }\n")!
	mut process := os.new_process(@VEXE)
	process.set_work_folder(project)
	filters := match kind {
		'symlink' { []string{} }
		'veb' { ['-o', '*.v,*.custom'] }
		else { ['--only-watch=*.v'] }
	}
	process.set_args(['-no-prod-options', 'watch', '--vwatchworker', ...filters, 'run', '.', marker])
	process.set_redirect_stdio()
	process.use_pgroup = true
	process.run()
	defer {
		if process.is_alive() { process.signal_pgkill() }
		process.wait()
		eprintln(process.stdout_slurp() + process.stderr_slurp())
		process.close()
	}
	assert wait_for_watch_marker(mut process, marker, 'first')
	stamp := os.file_last_mod_unix(main)
	match kind {
		'veb' {
			os.rm(marker)!
			data := os.join_path(project, 'data.custom')
			os.write_file(data, 'after')!
			os.utime(data, stamp + 1, stamp + 1)!
			assert wait_for_watch_marker(mut process, marker, 'first')
		}
		'delete', 'symlink' {
			os.rm(marker)!
			os.rm(feature)!
			assert wait_for_watch_marker(mut process, marker, 'first')
		}
		'import' {
			os.write_file(main, source.replace('import os', 'import os\nimport dep').replace("'first'", 'dep.value()'))!
			os.utime(main, stamp + 1, stamp + 1)!
			assert wait_for_watch_marker(mut process, marker, 'added')
			os.write_file(module_file, "module dep\npub fn value() string { return 'changed' }\n")!
			os.utime(module_file, stamp + 2, stamp + 2)!
			assert wait_for_watch_marker(mut process, marker, 'changed')
		}
		else {
			os.write_file(main, source.replace('first', 'other'))!
			os.utime(main, stamp, stamp)!
			assert wait_for_watch_marker(mut process, marker, 'other')
			os.write_file(main, source.replace('first', 'second'))!
			assert wait_for_watch_marker(mut process, marker, 'second')
			// An unchanged file aging out of the checksum window must not cause a restart.
			os.rm(marker)!
			time.sleep(3 * time.second)
			assert process.is_alive()
			assert !os.exists(marker)
		}
	}
}

fn test_watch_delete() { watch_edit('delete')! }

fn test_watch_deleted_symlink_with_watched_target() {
	$if !windows {
		watch_edit('symlink')!
	}
}

fn test_watch_import() { watch_edit('import')! }

fn test_watch_same_second() { watch_edit('same_second')! }

fn test_watch_veb_respects_short_only_watch() {
	$if !windows {
		watch_edit('veb')!
	}
}
