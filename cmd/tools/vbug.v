import os
import term
import readline
import vbugreport

fn elog(msg string) {
	eprintln(term.ecolorize(term.gray, msg))
}

fn olog(msg string) {
	println(term.colorize(term.green, msg))
}

fn vversion() string {
	vexe := os.getenv('VEXE')
	return os.exec([vexe, 'version']).output.trim_space()
}

// get output from `v doctor`
fn get_vdoctor_output(is_verbose bool) string {
	vexe := os.getenv('VEXE')
	verbose_flag := if is_verbose { '-v' } else { '' }
	result := os.exec([vexe, ...(os.split_args(verbose_flag) or { panic(err) }), 'doctor'])
	if result.exit_code != 0 {
		elog('> unable to get `v doctor` output: ${result.output}')
		return ''
	}
	return result.output
}

fn runv(label string, user_cmd []string) os.Result {
	mut result := os.Result{}
	elog('> ${label} using: ${term.ecolorize(term.magenta, user_cmd.map(os.quoted_path(it)).join(' '))}')
	result = os.exec(user_cmd)
	print(result.output)
	return result
}

// get output from `./v -g -o vdbg cmd/v && ./vdbg -user_args run file.v`
fn get_v_build_output(is_verbose bool, is_yes bool, file_path string, user_args []string, generated_file string) string {
	mut result := os.Result{}
	mut vexe := os.getenv('VEXE')

	// prepare a V compiler with -g to have better backtraces if possible
	wd := os.getwd()
	vroot := @VMODROOT
	os.chdir(vroot) or {}
	verbose_flags := if is_verbose { ['-v'] } else { []string{} }
	vdbg_path := $if windows { '${vroot}/vdbg.exe' } $else { '${vroot}/vdbg' }
	vdbg_compilation_cmd := [vexe, ...verbose_flags, '-g', '-o', vdbg_path, 'cmd/v']
	result = runv('Prepare vdbg', vdbg_compilation_cmd)
	os.chdir(wd) or {}

	if result.exit_code == 0 {
		vexe = vdbg_path
	} else {
		elog('> unable to compile V in debug mode: ${result.output}\ncommand: ${vdbg_compilation_cmd}\n')
	}

	result = runv('Compile', [vexe, ...verbose_flags, ...user_args, file_path])
	defer {
		os.rm(vdbg_path) or {
			if is_verbose {
				elog('> unable to delete `vdbg`: ${err}')
			}
		}
	}
	if result.exit_code == 0 {
		real_generated_file := os.real_path(generated_file)
		defer {
			os.rm(generated_file) or {
				if is_verbose {
					elog('> unable to delete generated file: ${err}')
				}
			}
		}
		run := is_yes
			|| ask('It looks like the compilation went well, do you want to run the file?')
		if run {
			result = runv('Run', [real_generated_file])
			if result.exit_code == 0 && !is_yes {
				elog('> The file ran correctly as well.')
				confirm_or_exit('Are you sure you want to continue?')
			}
		}
	}
	return result.output
}

fn ask(msg string) bool {
	prompt := os.input_opt(term.colorize(term.bright_white, '${msg} [Y/n] ')) or { 'y' }
	return prompt == '' || prompt[0].ascii_str().to_lower() != 'n'
}

fn confirm_or_exit(msg string) {
	if !ask(msg) {
		exit(1)
	}
}

fn main() {
	unbuffer_stdout()
	mut compiler_args := []string{}
	mut file_path := ''
	is_verbose := '-v' in os.args
	is_yes := '-y' in os.args

	mut output_path := ''
	mut expect_output := false
	for arg in os.args[1..] {
		if expect_output {
			output_path = arg
			compiler_args << arg
			expect_output = false
			continue
		}
		if arg == '-o' {
			compiler_args << arg
			expect_output = true
			continue
		}
		if arg == 'bug' {
			continue
		}
		if arg.ends_with('.v') || arg.ends_with('.vsh') || arg.ends_with('.vv') {
			if file_path != '' {
				elog('> v bug: only one V file can be submitted')
				exit(1)
			}
			file_path = arg
		} else {
			if arg !in ['-y', '-v'] {
				compiler_args << arg
			}
		}
	}

	if expect_output {
		elog('> v bug: missing path after -o')
		exit(1)
	}
	if file_path == '' {
		elog('> v bug: no v file listed to report')
		exit(1)
	}

	os.unsetenv('VCOLORS')
	// collect error information
	// output from `v doctor`
	vdoctor_output := get_vdoctor_output(is_verbose)
	// file content
	file_content := os.read_file(file_path) or {
		elog('> unable to get file "${file_path}" content: ${err}')
		''
	}

	user_args := compiler_args.map(os.quoted_path(it)).join(' ')
	generated_file := vbugreport.output_path(file_path, output_path)
	build_output := get_v_build_output(is_verbose, is_yes, file_path.clone(), compiler_args,
		generated_file.clone())

	// ask the user if he wants to submit even after an error
	if !is_yes && (vdoctor_output == '' || file_content == '' || build_output == '') {
		elog('> Error while retrieving the information.')
		confirm_or_exit('Do you want to continue?')
	}

	expected_result := readline.read_line('What did you expect to see? ') or {
		// Ctrl-C was pressed
		elog('\nCanceled')
		exit(1)
	}
	// open prefilled issue creation page, or print link as a fallback

	if !is_yes && vdoctor_output.contains('behind V master') {
		olog('> It looks like your installation of V is outdated.')
		olog('> We advise you to run `v up` before submitting an issue.')
		confirm_or_exit('Are you sure you want to continue?')
	}

	report := vbugreport.new_bug_report(file_path.clone(), generated_file, user_args, expected_result,
		vversion(), vdoctor_output, file_content, build_output)
	delivery := vbugreport.prepare_bug_report_delivery(report, file_path)
	if delivery.mode == .local_report {
		os.write_file(delivery.local_report_path, delivery.local_report_body) or {
			elog('> unable to write the bug report file `${delivery.local_report_path}`: ${err}')
		}
		elog('> The full bug report is too large to prefill on GitHub.')
		elog('> The full report was saved to `${delivery.local_report_path}`.')
		elog('> Open the bug form below, then paste the saved markdown sections or attach the file:')
	}
	os.open_uri(delivery.uri) or {
		if is_verbose {
			elog(err.str())
		}
		olog(delivery.uri)
	}
}
