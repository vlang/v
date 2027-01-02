import arrays.parallel
import os
import v.cmdexec

fn run_tool_help(args ...string) os.Result {
	// Some topics delegate to a tool's --help. Pass the flag to nested V
	// invocations too, so printing help does not require an optimized build.
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS': (os.getenv('VFLAGS') + ' -no-prod-options').trim_space()
	})
}

fn test_help() {
	res := os.exec([@VEXE, 'help'])
	assert res.exit_code == 0
	assert res.output.starts_with('V is a tool for managing V source code.')
	assert res.output.contains('executable if V created it for this run.')
	assert res.output.contains('Compile and run a V program, keeping the')
	assert res.output.contains('executable for reuse.')
}

fn test_help_as_short_option() {
	res := os.exec([@VEXE, '-h'])
	assert res.exit_code == 0
	assert res.output.starts_with('V is a tool for managing V source code.')
}

fn test_help_as_long_option() {
	res := os.exec([@VEXE, '--help'])
	assert res.exit_code == 0
	assert res.output.starts_with('V is a tool for managing V source code.')
}

fn test_all_topics() {
	help_dir := os.join_path(@VEXEROOT, 'vlib', 'v', 'help')
	topic_paths := os.walk_ext(help_dir, '.txt')
	topics := topic_paths.map(os.file_name(it).replace('.txt', ''))
	// The other topic's one-line summary appears in the command list.
	expected := {
		'attest': ['v attest keygen [-o FILE]', 'v attest MODULE -key FILE [-o FILE]',
			'v attest verify FILE']
		'build':  ['* `fastc`', 'available on macOS, Linux, and Windows',
			'`v -compile-backend fastc self`', 'full compiler when an omitted backend is selected',
			'See `v help vsh`']
		'other':  ['List, install, update and remove the agent skills']
		'run':    ['If `v run` created the executable for this run',
			'If the executable already existed before the command']
		'up':     ['-skills', 'Refresh the installed agent skills', 'reported but left alone']
		'vsh':    ['v build script.vsh', '`os` types still need it (`os.File`)']
		'vvmrc':  ['v test, v fmt, v vet, v doc and other tools all use',
			'the command stops with an error', 'set V_SKIP_VVMRC=1 to bypass the pin']
	}
	for topic in expected.keys() {
		assert topic in topics, 'missing help topic ${topic}'
	}
	// Some topics build a tool on first use. Limit concurrent builds while checking every topic.
	results := parallel.amap(topics, fn (topic string) os.Result {
		return run_tool_help('help', topic)
	}, workers: 4)
	for i, topic in topics {
		res := results[i]
		assert res.exit_code == 0, res.output
		assert res.output != ''
		for text in expected[topic] {
			assert res.output.contains(text), '${topic}: ${res.output}'
		}
	}
}

fn test_build_help_describes_opt_in_c_error_reports() {
	res := os.exec([@VEXE, 'help', 'build'])
	assert res.exit_code == 0, res.output
	assert res.output.contains('locally and sends nothing by default'), res.output
	assert res.output.contains('To opt in to sending the primary C'), res.output
	assert res.output.contains('V_C_ERROR_BUG_REPORT_DISABLED=1 disables sending even when a URL is set'), res.output
	assert !res.output.contains('metadata to https://bugs.vlang.io.'), res.output
	// Every mention of the receiver must name its real endpoint; a POST to the bare host
	// returns HTTP 404, and only the exact endpoint URL is skipped for tests and CI.
	assert res.output.contains('https://bugs.vlang.io/bug-report'), res.output
	assert res.output.count('https://bugs.vlang.io') == res.output.count('https://bugs.vlang.io/bug-report'), res.output
}

fn test_unknown_topic() {
	res := os.exec([@VEXE, 'help', 'abc'])
	assert res.exit_code == 1, res.output
	assert res.output.starts_with('error: unknown help topic "abc".')
}

fn test_topics_output() {
	res := os.exec([@VEXE, 'help', 'topics'])
	assert res.exit_code == 0, res.output
	assert res.output != '', res.output
	assert !res.output.contains('default')
}

fn test_topic_sub_help() {
	res := run_tool_help('fmt', '--help')
	assert res.exit_code == 0, res.output
	assert res.output != ''
}

fn test_help_topic_with_cli_mod() {
	res := run_tool_help('help', 'init')
	assert res.exit_code == 0, res.output
	assert res.output.contains('Usage: v init [flags]')
	assert res.output.contains('Sets up a V project within the current directory.')
	assert res.output.contains('Flags:')
	// A long description continues on the next line.
	assert res.output.fields().join(' ').contains('--bin Use the template for an executable application [default]')
	assert res.output.contains('--lib               Use the template for a library project.')
}
