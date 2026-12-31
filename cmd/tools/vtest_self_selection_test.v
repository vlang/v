import os
import v.pref
import v.cmdexec
import v.util.vtest.native_fixture

const self_selection_dir = os.join_path(os.vtmp_dir(), 'vtest_self_runner_${os.getpid()}')
const self_selection_tool = os.join_path(self_selection_dir, 'vtest-self.exe')

// The fixtures live in the V root, because `v test-self` takes folders relative to it.
const self_selection_prefix = 'vtest_self_selection_'
const self_environment_prefix = 'vtest_self_environment_'
const self_shards_prefix = 'vtest_self_shards_'

fn testsuite_begin() {
	// A run that `v test` killed at its time limit never reached its deferred cleanup.
	for prefix in [self_selection_prefix, self_environment_prefix, self_shards_prefix] {
		native_fixture.remove_stale_folders(@VEXEROOT, prefix)
	}
	os.mkdir_all(self_selection_dir) or { panic(err) }
	build := cmdexec.run_with_timeout(@VEXE, ['-nocache', '-gc', 'none', '-o', self_selection_tool,
		os.join_path(@VMODROOT, 'cmd', 'tools', 'vtest-self.v')], 180_000)
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(self_selection_dir) or {}
}

fn test_test_self_discovers_host_architecture_files() {
	root := os.join_path(@VEXEROOT, '${self_selection_prefix}${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture_dir := os.join_path(root, 'parent.with.dots')
	os.mkdir_all(fixture_dir)!
	host_arch := pref.host_arch()
	// An alternate spelling of the host architecture selects the same files.
	mut host_spellings := [host_arch]
	if host_arch == 'amd64' {
		host_spellings << 'x86_64'
	} else if host_arch == 'arm64' {
		host_spellings << 'aarch64'
	}
	other_arch := if host_arch == 'amd64' { 'arm64' } else { 'amd64' }
	for spelling in host_spellings {
		marker := os.join_path(root, 'executed_${spelling}')
		literal_marker := marker.replace('\\', '\\\\').replace("'", "\\'")
		os.write_file(os.join_path(fixture_dir, 'host_test.${spelling}.v'),
			"import os\nfn test_host() { os.write_file('${literal_marker}', 'executed')! }\n")!
	}
	for name in ['other_test.${other_arch}.v', 'backend_test.wasm.v', 'unknown_test.unknown.v',
		'not_a_fixture.${host_arch}.v'] {
		os.write_file(os.join_path(fixture_dir, name), 'deliberately invalid V source\n')!
	}
	keys := ['VEXE', 'VTEST_ONLY', 'VTEST_ONLY_FN', 'VTEST_SELF_SHARD_COUNT', 'VTEST_SELF_SHARD_INDEX']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) { old_values[key] = value }
		os.unsetenv(key)
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.setenv('VEXE', @VEXE, true)
	relative_dir := os.join_path(os.base(root), 'parent.with.dots')
	result := cmdexec.run_with_timeout(self_selection_tool, ['-gc', 'none', 'test-self', relative_dir], 120_000)
	assert result.exit_code == 0, result.output
	assert result.output.contains('${host_spellings.len} passed, ${host_spellings.len} total'), result.output
	for spelling in host_spellings {
		assert os.read_file(os.join_path(root, 'executed_${spelling}'))! == 'executed'
	}
}

fn test_test_self_keeps_environment_flags_out_of_nested_compilers() {
	root := os.join_path(@VEXEROOT, '${self_environment_prefix}${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(root, 'environment_test.v')
	os.write_file(fixture, 'import os
fn test_environment() {
	assert os.getenv("VFLAGS") == ""
	\$if vtest_self_environment_define ? {
		assert true
	} \$else {
		assert false, "environment compiler flags were lost"
	}
}
')!
	keys := ['VEXE', 'VFLAGS', 'VTEST_ONLY', 'VTEST_ONLY_FN', 'VTEST_SELF_SHARD_COUNT',
		'VTEST_SELF_SHARD_INDEX']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) { old_values[key] = value }
		os.unsetenv(key)
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.setenv('VEXE', @VEXE, true)
	os.setenv('VFLAGS', '-cc ${@CCOMPILER} -d vtest_self_environment_define', true)
	result := cmdexec.run_with_timeout(self_selection_tool, ['test-self', os.base(root)], 120_000)
	assert result.exit_code == 0, result.output
	assert result.output.contains('1 passed, 1 total'), result.output
}

fn test_test_self_shards_keep_the_tests_of_a_folder_together() {
	root := os.join_path(@VEXEROOT, '${self_shards_prefix}${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	markers := os.join_path(root, 'markers')
	os.mkdir_all(markers)!
	literal_markers := markers.replace('\\', '\\\\').replace("'", "\\'")
	folders := {
		'alpha': ['a1', 'a2', 'a3', 'a4']
		'beta':  ['b1', 'b2', 'b3']
		'gamma': ['c1', 'c2']
		'delta': ['d1']
	}
	for folder, names in folders {
		dir := os.join_path(root, 'suite', folder)
		os.mkdir_all(dir)!
		for name in names {
			// Model nested autofree builds without launching them in this selection test.
			cost_marker := if name in ['a1', 'd1'] {
				"fn compile_probe() { _ = os.exec([@VEXE, '-autofree', 'probe.v']) }\n"
			} else {
				''
			}
			os.write_file(os.join_path(dir, '${name}_test.v'),
				"import os\n${cost_marker}fn test_${name}() { os.write_file(os.join_path('${literal_markers}', '${name}_' + os.getenv('VTEST_SELF_SHARD_INDEX')), '')! }\n")!
		}
	}
	keys := ['VEXE', 'VFLAGS', 'VTEST_ONLY', 'VTEST_ONLY_FN', 'VTEST_LIST_UNITS',
		'VTEST_SELF_SHARD_COUNT', 'VTEST_SELF_SHARD_INDEX']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) { old_values[key] = value }
		os.unsetenv(key)
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.setenv('VEXE', @VEXE, true)
	os.setenv('VTEST_SELF_SHARD_COUNT', '2', true)
	suite := os.join_path(os.base(root), 'suite')
	for shard in 0 .. 2 {
		os.setenv('VTEST_SELF_SHARD_INDEX', shard.str(), true)
		result := cmdexec.run_with_timeout(self_selection_tool, ['-gc', 'none', 'test-self', suite],
			120_000)
		assert result.exit_code == 0, result.output
	}
	mut ran := os.ls(markers)!
	ran.sort()
	// Every file runs once, in the shard of the other files of its folder.
	assert ran.len == 10, ran.str()
	for _, names in folders {
		mut shards := map[string]bool{}
		for name in names {
			found := ran.filter(it.all_before_last('_') == name)
			assert found.len == 1, '${name}: ${ran}'
			shards[found[0].all_after_last('_')] = true
		}
		assert shards.len == 1, '${names}: ${ran}'
	}
	assert ran.contains('a1_0') && ran.contains('d1_0'), ran.str()

	// Plan both MemorySanitizer modes on hosts with or without the runtime.
	plan := os.join_path(root, 'units')
	os.setenv('VTEST_LIST_UNITS', plan, true)
	for mode in [['-cflags', '-fsanitize=memory', 'test-self'], ['test-self', '-msan-compiler']] {
		mut planned := map[string]int{}
		for shard in 0 .. 2 {
			os.setenv('VTEST_SELF_SHARD_INDEX', shard.str(), true)
			result := cmdexec.run_with_timeout(self_selection_tool, ['-gc', 'none', ...mode, suite],
				120_000)
			assert result.exit_code == 0, result.output
			for file in os.read_lines(plan)!.filter(it != '') {
				name := os.base(file).all_before('_test.v')
				assert name !in planned, '${name} appears in both shards'
				planned[name] = shard
			}
		}
		assert planned.len == ran.len, planned.str()
		for _, names in folders {
			for name in names {
				assert name in planned
				assert planned[name] == planned[names[0]], '${names}: ${planned}'
			}
		}
		if '-msan-compiler' in mode {
			assert planned['a1'] == planned['d1'], '${mode}: ${planned}'
			assert planned['b1'] != planned['a1'], '${mode}: ${planned}'
		} else {
			assert planned['a1'] != planned['d1'], '${mode}: ${planned}'
		}
	}
}
