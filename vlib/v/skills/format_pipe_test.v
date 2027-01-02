import os

fn test_fmt_pipe_check_modes() {
	path := os.join_path(os.vtmp_dir(), 'pipe_fmt_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	for code, flag in ['-l', '-verify', '-c'] {
		for input in ['fn  main() {}\n', 'fn main() {}\n'] {
			os.write_file(path, input)!
			mut p := os.new_process(@VEXE)
			p.set_args(['-no-prod-options', 'fmt', flag])
			p.set_redirect_stdio()
			p.set_stdin_path(path)
			p.wait()
			output := p.stdout_slurp() + p.stderr_slurp()
			p.close()
			if input.starts_with('fn  ') {
				assert p.code == code, output
				assert output.contains('stdin'), output
			} else {
				assert p.code == 0, output
				assert output == '', output
			}
		}
	}
}
