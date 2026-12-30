module main

import os
import rand
import test_utils { cmd_ok_args }

const help_test_exe = os.executable()
const help_test_path = os.join_path(os.vtmp_dir(), 'vpm_help_test_${rand.ulid()}')

// The test binary doubles as the VPM CLI, so checking help output does not need
// the launcher to build the tool again.
fn testsuite_begin() {
	if os.args.len > 1 && parse_vpm_command(os.args[1..]) != '' {
		main()
		exit(0)
	}
	test_utils.set_test_env(help_test_path)
	os.setenv('VEXE', @VEXE, true)
}

fn testsuite_end() {
	os.rmdir_all(help_test_path) or {}
}

fn help_args(command string, flag string) []string {
	return [help_test_exe, command, flag]
}

// Every vpm subcommand answers --help with its own help topic, before doing any
// work that ignores the flag.
fn test_vpm_commands_print_their_own_help() {
	for command in ['upgrade', 'outdated', 'list', 'show', 'audit', 'attest'] {
		expected := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'v', 'help', 'vpm',
			'${command}.txt'))!.trim_space()
		for flag in ['--help', '-h'] {
			res := cmd_ok_args(@LOCATION, help_args(command, flag))
			assert res.output.trim_space() == expected, '${command} ${flag}: ${res.output}'
		}
	}
}
