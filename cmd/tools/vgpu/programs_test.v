module main

import os

const testdata = os.join_path(@VMODROOT, 'cmd', 'tools', 'vgpu', 'testdata')

fn testsuite_begin() {
	$if macos && arm64 {
		// Metal in a virtual machine has a paravirtual GPU, whose driver cannot compile the kernels.
		if os.exec(['sysctl', '-n', 'kern.hv_vmm_present']).output.trim_space() == '1' {
			eprintln('> skipping: the GPU of a macOS virtual machine cannot run the compiler')
			exit(0)
		}
	} $else {
		exit(0)
	}
}

// selected returns the fixtures with the extension `ext`; VGPU_ONLY=a,b limits them by name.
fn selected(folder string, ext string) ![]string {
	only := os.getenv('VGPU_ONLY').split(',').filter(it != '')
	mut names := os.ls(os.join_path(testdata, folder))!.filter(it.ends_with(ext))
	names.sort()
	return names.filter(only.len == 0 || it.all_before_last('.') in only).map(os.join_path(testdata,
		folder, it))
}

// Each program must print what standard V prints, which is recorded in its .out file.
fn test_programs() ! {
	program := os.join_path(os.temp_dir(), 'vgpu_program_${os.getpid()}')
	defer {
		os.rm(program) or {}
	}
	mut failed := []string{}
	for input in selected('programs', '.v')! {
		build(input, program) or {
			failed << err.msg()
			continue
		}
		run := os.exec([program])
		expected := os.read_file(input.all_before_last('.') + '.out')!
		if run.exit_code != 0 || run.output != expected {
			failed << '${input}: exit code ${run.exit_code}, output:\n${run.output}'
		}
	}
	assert failed.len == 0, failed.join('\n')
}

// A rejected/*.txt file is a program with BODY in it, a line `---`, and one invalid BODY per line.
// Standard V rejects all of them. `\n` stands for a line break.
fn test_rejected_forms() ! {
	input := os.join_path(os.temp_dir(), 'vgpu_rejected_${os.getpid()}.v')
	program := input.all_before_last('.')
	defer {
		os.rm(input) or {}
		os.rm(program) or {}
	}
	mut accepted := []string{}
	for path in selected('rejected', '.txt')! {
		source := os.read_file(path)!
		template := source.all_before('\n---\n')
		for line in source.all_after('\n---\n').split_into_lines().filter(it != '') {
			os.write_file(input, template.replace('BODY', line.replace('\\n', '\n')))!
			build(input, program) or { continue }
			accepted << '${os.file_name(path)}: ${line}'
		}
	}
	assert accepted.len == 0, accepted.join('\n')
}
