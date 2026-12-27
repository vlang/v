import os
import v.cmdexec

fn test_complete_setup_quotes_the_executable() {
	exe := os.join_path(os.vtmp_dir(), 'complete_setup_${os.getpid()}' + $if windows { '.exe' } $else { '' })
	defer { os.rm(exe) or {} }
	src := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vcomplete.v')
	build := os.exec([@VEXE, '-o', exe, src])
	assert build.exit_code == 0, build.output
	for shell in ['bash', 'zsh', 'fish', 'powershell'] {
		res := cmdexec.run_in_merged_with_env(exe, ['complete', 'setup', shell], '', {
			'VEXE': "/my user's/v"
		})
		assert res.exit_code == 0, res.output
		expected := match shell {
			'powershell' { "& '/my user''s/v'" }
			'fish' { "'/my user\\'s/v'" }
			else { "'/my user'\\''s/v'" }
		}
		assert res.output.contains(expected + ' complete ' + shell), res.output
	}
}
