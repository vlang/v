import os
import v.cmdexec

const vexe = os.getenv_opt('VEXE') or { @VEXE }

// A path after `\\?\` has to be absolute, with backslashes only. VTMP can be set to others.
const root = os.join_path(os.abs_path(os.vtmp_dir()).replace('/', '\\'),
	'session_cleanup_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(root)!
}

fn testsuite_end() {
	// `\\?\` also reaches what a failed test leaves here.
	os.rmdir_all(r'\\?\' + root) or {}
}

// A session folder that cannot be removed stays behind, and the run that passed still passes.
fn test_a_session_that_cannot_be_removed_still_passes() {
	fixture := os.join_path(root, 'denies_removal_test.v')
	os.write_file(fixture, [
		'import os',
		'',
		'fn test_denies_removal() {',
		"	dir := os.join_path(os.vtmp_dir(), 'held')",
		'	os.mkdir_all(dir)!',
		"	file := os.join_path(dir, 'kept.txt')",
		"	os.write_file(file, 'kept')!",
		"	assert os.exec(['icacls', file, '/deny', '*S-1-1-0:(DE)']).exit_code == 0",
		"	assert os.exec(['icacls', dir, '/deny', '*S-1-1-0:(DC)']).exit_code == 0",
		"	os.write_file(os.getenv('SESSION_CLEANUP_RAN'), os.vtmp_dir())!",
		'}',
	].join('\n'))!
	vtmp := os.join_path(root, 'denied')
	os.mkdir_all(vtmp)!
	defer {
		os.exec(['icacls', vtmp, '/reset', '/T', '/Q'])
	}
	ran := vtmp + '.ran'
	result := cmdexec.run_in_merged_with_env(vexe, ['test', fixture], root, {
		'VTMP':                vtmp
		'SESSION_CLEANUP_RAN': ran
		'VTEST_KEEP_SESSION':  ''
		'VTEST_ONLY':          ''
		'VTEST_ONLY_FN':       ''
		'VFLAGS':              ''
		'VOSARGS':             ''
	})
	assert result.exit_code == 0, result.output
	session := os.read_file(ran)!
	assert os.exists(os.join_path(session, 'held', 'kept.txt')), session
}

// A test that passes can leave files whose names end in a dot or a space, for example when it
// still has them open as it cleans up. A plain path does not reach them, and `v wipe-cache` then
// refuses the whole session folder, so the runner has to remove them.
fn test_a_passing_session_leaves_no_unreachable_names_behind() {
	fixture := os.join_path(root, 'leaves_names_test.v')
	os.write_file(fixture, [
		'import os',
		'',
		'fn test_leaves_names() {',
		"	dir := os.join_path(os.vtmp_dir(), 'left')",
		'	os.mkdir_all(dir)!',
		"	os.write_file(r'\\\\?\\' + dir + r'\\x.', 'dot')!",
		"	os.write_file(r'\\\\?\\' + dir + r'\\x ', 'space')!",
		'	assert os.ls(dir)!.len == 2',
		"	os.write_file(os.getenv('SESSION_CLEANUP_RAN'), os.vtmp_dir())!",
		'}',
	].join('\n'))!
	for how, args in {
		'v test':      [vexe, 'test', fixture]
		'v file_test': [vexe, fixture]
	} {
		vtmp := os.join_path(root, how.replace(' ', '_'))
		os.mkdir_all(vtmp)!
		ran := vtmp + '.ran'
		// Suite selection applies to this test file; the fixture needs to run in full.
		result := cmdexec.run_in_merged_with_env(args[0], args[1..], root, {
			'VTMP':                vtmp
			'SESSION_CLEANUP_RAN': ran
			'VTEST_KEEP_SESSION':  ''
			'VTEST_ONLY':          ''
			'VTEST_ONLY_FN':       ''
			'VFLAGS':              ''
			'VOSARGS':             ''
		})
		assert result.exit_code == 0, '${how}: ${result.output}'
		session := os.read_file(ran)!
		assert os.file_name(session).starts_with('tsession_'), '${how}: ${session}'
		assert os.dir(session) == vtmp, '${how}: ${session}'
		// The session folder itself can stay, for example while a program in it still runs.
		assert !os.exists(os.join_path(session, 'left')), '${how}: ${session}'
	}
}
