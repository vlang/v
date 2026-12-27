import os
import v.cmdexec

fn check_input(args []string) os.Result {
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS': (os.getenv('VFLAGS') + ' -no-prod-options').trim_space()
	})
}

fn test_check_md_input() {
	path := os.join_path(os.vtmp_dir(), 'md_input_${os.getpid()}.md')
	defer { os.rm(path) or {} }
	assert check_input(['check-md', path]).exit_code != 0
	os.write_file(path, '文'.repeat(100))!
	assert check_input(['check-md', path]).exit_code == 0
	os.write_file(path, '文'.repeat(101))!
	assert check_input(['check-md', path]).exit_code != 0
	for nl in ['\n', '\r\n', '\r'] {
		for end in ['', nl] {
			text := ['# Title\rSubtitle\nParagraph', '', '```v okfmt', 'assert 1+1==2', '```'].join(nl) + end
			os.write_file(path, text)!
			res := check_input(['check-md', '-fix', path])
			assert res.exit_code == 0, res.output
			assert os.read_file(path)! == text.replace('1+1==2', '1 + 1 == 2')
		}
	}
}
