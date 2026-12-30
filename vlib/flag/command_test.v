@[has_globals]
module main

import flag
import os

__global (
	if_subcommands_parse_args_called bool
	flag_should_be_set_called        bool
	assert_flags_called              bool
	flag_is_set_in_subcommand_called bool
)

fn test_if_command_parses_empty_args() {
	mut cmd := flag.Command{
		name:    'command'
		execute: empty_func
	}
	cmd.parse(['command'])
	assert cmd.name == 'command' && cmd.args == []
}

fn test_if_command_parses_args() {
	mut cmd := flag.Command{
		name:    'command'
		execute: empty_func
	}
	cmd.parse(['command', 'arg0', 'arg1'])
	assert cmd.name == 'command' && cmd.args == ['arg0', 'arg1']
}

fn test_if_subcommands_parse_args() {
	mut cmd := flag.Command{
		name: 'command'
	}
	if_subcommands_parse_args_called = false
	subcmd := flag.Command{
		name:    'subcommand'
		execute: if_subcommands_parse_args_func
	}
	cmd.add_command(subcmd)
	cmd.parse(['command', 'subcommand', 'arg0', 'arg1'])
	assert if_subcommands_parse_args_called
}

fn test_if_subcommand_alias_parses_args() {
	mut cmd := flag.Command{
		name: 'command'
	}
	subcmd := flag.Command{
		name:    'subcommand'
		alias:   'sc'
		execute: if_subcommands_parse_args_func
	}
	cmd.add_command(subcmd)
	cmd.parse(['command', 'sc', 'arg0', 'arg1'])
}

fn if_subcommands_parse_args_func(cmd flag.Command) ! {
	if_subcommands_parse_args_called = true
	assert cmd.name == 'subcommand' && cmd.args == ['arg0', 'arg1']
}

fn test_default_subcommands() {
	mut cmd := flag.Command{
		name: 'command'
	}
	cmd.parse(['command'])
	assert cmd.commands.any(it.name == 'help')
	assert cmd.commands.any(it.name == 'man')

	cmd = flag.Command{
		name:    'command'
		version: '1.0.0'
	}
	cmd.parse(['command'])
	assert cmd.commands.any(it.name == 'version')
}

fn flag_should_be_set(cmd flag.Command) ! {
	flag_should_be_set_called = true
	opt := cmd.flags.get_string('flag')!
	assert opt == 'value'
}

fn test_if_flag_gets_set() {
	flag_should_be_set_called = false
	mut cmd := flag.Command{
		name:    'command'
		execute: flag_should_be_set
	}
	cmd.add_flag(flag.CommandOption{
		flag: .string
		name: 'flag'
	})
	cmd.parse(['command', '-flag', 'value'])
	assert flag_should_be_set_called
}

fn test_if_flag_gets_set_with_abbrev() {
	flag_should_be_set_called = false
	mut cmd := flag.Command{
		name:    'command'
		execute: flag_should_be_set
	}
	cmd.add_flag(flag.CommandOption{
		flag:   .string
		name:   'flag'
		abbrev: 'f'
	})
	cmd.parse(['command', '-f', 'value'])
	assert flag_should_be_set_called
}

fn test_if_flag_gets_set_with_long_arg() {
	flag_should_be_set_called = false
	mut cmd := flag.Command{
		name:       'command'
		execute:    flag_should_be_set
		posix_mode: true
	}
	cmd.add_flag(flag.CommandOption{
		flag:   .string
		name:   'flag'
		abbrev: 'f'
	})
	cmd.parse(['command', '--flag', 'value'])
	assert flag_should_be_set_called
}

fn assert_flags(cmd flag.Command) ! {
	assert_flags_called = true
	opt := cmd.flags.get_string('flag')!
	assert opt == 'value'
	value := cmd.flags.get_int('value')!
	assert value == 42
	flag2 := cmd.flags.get_string('flag-2')!
	assert flag2 == 'value-2'
}

fn test_if_multiple_flags_get_set() {
	assert_flags_called = false
	mut cmd := flag.Command{
		name:    'command'
		execute: assert_flags
	}
	cmd.add_flag(flag.CommandOption{
		flag: .string
		name: 'flag'
	})
	cmd.add_flag(flag.CommandOption{
		flag: .string
		name: 'flag-2'
	})
	cmd.add_flag(flag.CommandOption{
		flag: .int
		name: 'value'
	})
	cmd.parse(['command', '-flag=value', '-value', '42', '-flag-2', 'value-2'])
	assert assert_flags_called
}

fn test_flag_value_keeps_equals_signs_after_the_first_one() {
	mut cmd := flag.Command{
		name: 'command'
	}
	cmd.add_flag(flag.CommandOption{
		flag: .string
		name: 'name'
	})
	cmd.parse(['command', '-name=a=b'])
	assert cmd.flags.get_string('name')! == 'a=b'
}

fn test_if_required_flags_get_set() {
	assert_flags_called = false
	mut cmd := flag.Command{
		name:    'command'
		execute: assert_flags
	}
	cmd.add_flag(flag.CommandOption{
		flag: .string
		name: 'flag'
	})
	cmd.add_flag(flag.CommandOption{
		flag: .string
		name: 'flag-2'
	})
	cmd.add_flag(flag.CommandOption{
		flag:     .int
		name:     'value'
		required: true
	})
	cmd.parse(['command', '-flag', 'value', '-value', '42', '-flag-2', 'value-2'])
	assert assert_flags_called
}

fn flag_is_set_in_subcommand(cmd flag.Command) ! {
	flag_is_set_in_subcommand_called = true
	opt := cmd.flags.get_string('flag') or { panic(err) }
	assert opt == 'value'
}

fn test_if_flag_gets_set_in_subcommand() {
	mut cmd := flag.Command{
		name:    'command'
		execute: empty_func
	}
	flag_is_set_in_subcommand_called = false
	mut subcmd := flag.Command{
		name:    'subcommand'
		execute: flag_is_set_in_subcommand
	}
	subcmd.add_flag(flag.CommandOption{
		flag: .string
		name: 'flag'
	})
	cmd.add_command(subcmd)
	cmd.parse(['command', 'subcommand', '-flag', 'value'])
	assert flag_is_set_in_subcommand_called
}

fn test_if_global_flag_gets_set_in_subcommand() {
	mut cmd := flag.Command{
		name:    'command'
		execute: empty_func
	}
	cmd.add_flag(flag.CommandOption{
		flag:   .string
		name:   'flag'
		global: true
	})
	flag_is_set_in_subcommand_called = false
	subcmd := flag.Command{
		name:    'subcommand'
		execute: flag_is_set_in_subcommand
	}
	cmd.add_command(subcmd)
	cmd.parse(['command', '-flag', 'value', 'subcommand'])
	assert flag_is_set_in_subcommand_called
}

fn test_command_setup() {
	mut cmd := flag.Command{
		name:     'root'
		commands: [
			flag.Command{
				name:     'child'
				commands: [
					flag.Command{
						name: 'child-child'
					},
				]
			},
		]
	}
	assert isnil(cmd.commands[0].parent)
	assert isnil(cmd.commands[0].commands[0].parent)
	cmd.setup()
	assert cmd.commands[0].parent.name == 'root'
	assert cmd.commands[0].commands[0].parent.name == 'child'
}

fn test_help_message_lists_command_aliases() {
	cmd := flag.Command{
		name:        'command'
		description: 'description'
		commands:    [
			flag.Command{
				name:        'sub'
				alias:       's'
				description: 'subcommand'
			},
		]
	}
	assert cmd.help_message() == r'Usage: command [commands]

description

Commands:
  sub (s)             subcommand
'
}

fn test_manpage_lists_command_aliases() {
	mut cmd := flag.Command{
		name:        'command'
		description: 'description'
		commands:    [
			flag.Command{
				name:        'sub'
				alias:       's'
				description: 'subcommand'
			},
		]
	}
	cmd.setup()
	assert cmd.manpage().after_char(`\n`) == r'.Dt COMMAND 1
.Os
.Sh NAME
.Nm command
.Nd description
.Sh SYNOPSIS
.Nm command
.Nm command
.Ar subcommand
.Sh DESCRIPTION
description
.Pp
The subcommands are as follows:
.Bl -tag -width indent
.It Cm sub Pq Cm s
subcommand
.El
.Sh SEE ALSO
.Xr command-sub 1
'
}

// helper functions
fn empty_func(cmd flag.Command) ! {
}

fn test_if_string_flag_parses() {
	mut opt := flag.CommandOption{
		flag: .string
		name: 'flag'
	}
	opt.parse(['-flag', 'value1'], false) or { panic(err) }
	mut value := opt.get_string() or { panic(err) }
	assert value == 'value1'

	opt = flag.CommandOption{
		flag: .string
		name: 'flag'
	}
	opt.parse(['-flag=value2'], false) or { panic(err) }
	value = opt.get_string() or { panic(err) }
	assert value == 'value2'

	opt = flag.CommandOption{
		flag: .string_array
		name: 'flag'
	}
	opt.parse(['-flag=value1'], false) or { panic(err) }
	opt.parse(['-flag=value2'], false) or { panic(err) }
	mut values := opt.get_strings() or { panic(err) }
	assert values == ['value1', 'value2']
}

fn test_if_bool_flag_parses() {
	mut opt := flag.CommandOption{
		flag: .bool
		name: 'flag'
	}
	mut value := false
	opt.parse(['-flag'], false) or { panic(err) }
	value = opt.get_bool() or { panic(err) }
	assert value == true
	opt.parse(['-flag', 'false'], false) or { panic(err) }
	value = opt.get_bool() or { panic(err) }
	assert value == false
	opt.parse(['-flag', 'true'], false) or { panic(err) }
	value = opt.get_bool() or { panic(err) }
	assert value == true
	opt.parse(['-flag=false'], false) or { panic(err) }
	value = opt.get_bool() or { panic(err) }
	assert value == false
	opt.parse(['-flag=true'], false) or { panic(err) }
	value = opt.get_bool() or { panic(err) }
	assert value == true
}

fn test_if_int_flag_parses() {
	mut opt := flag.CommandOption{
		flag: .int
		name: 'flag'
	}

	mut value := 0
	opt.parse(['-flag', '42'], false) or { panic(err) }
	value = opt.get_int() or { panic(err) }
	assert value == 42

	opt = flag.CommandOption{
		flag: .int
		name: 'flag'
	}

	opt.parse(['-flag=45'], false) or { panic(err) }
	value = opt.get_int() or { panic(err) }
	assert value == 45

	opt = flag.CommandOption{
		flag: .int_array
		name: 'flag'
	}

	opt.parse(['-flag=42'], false) or { panic(err) }
	opt.parse(['-flag=45'], false) or { panic(err) }
	mut values := opt.get_ints() or { panic(err) }
	assert values == [42, 45]
}

fn test_if_float_flag_parses() {
	mut opt := flag.CommandOption{
		flag: .float
		name: 'flag'
	}
	mut value := f64(0)
	opt.parse(['-flag', '3.14158'], false) or { panic(err) }
	value = opt.get_float() or { panic(err) }
	assert value == 3.14158

	opt = flag.CommandOption{
		flag: .float
		name: 'flag'
	}

	opt.parse(['-flag=3.14159'], false) or { panic(err) }
	value = opt.get_float() or { panic(err) }
	assert value == 3.14159

	opt = flag.CommandOption{
		flag: .float_array
		name: 'flag'
	}

	opt.parse(['-flag=3.1'], false) or { panic(err) }
	opt.parse(['-flag=1.3'], false) or { panic(err) }
	mut values := opt.get_floats() or { panic(err) }
	assert values == [3.1, 1.3]
}

fn test_if_flag_parses_with_abbrev() {
	mut opt := flag.CommandOption{
		flag:   .bool
		name:   'flag'
		abbrev: 'f'
	}
	mut value := false
	opt.parse(['--flag'], true) or { panic(err) }
	value = opt.get_bool() or { panic(err) }
	assert value == true

	value = false
	opt = flag.CommandOption{
		flag:   .bool
		name:   'flag'
		abbrev: 'f'
	}
	opt.parse(['-f'], true) or { panic(err) }
	value = opt.get_bool() or { panic(err) }
	assert value == true
}

fn test_if_multiple_value_on_single_value() {
	mut opt := flag.CommandOption{
		flag: .float
		name: 'flag'
	}

	opt.parse(['-flag', '3.14158'], false) or { panic(err) }

	if _ := opt.parse(['-flag', '3.222'], false) {
		panic("No multiple value flag don't raise an error!")
	} else {
		assert true
	}
}

fn test_default_value() {
	mut opt := flag.CommandOption{
		flag:          .float
		name:          'flag'
		default_value: ['1.234']
	}

	opt.parse(['-flag', '3.14158'], false) or { panic(err) }
	mut value := opt.get_float() or { panic(err) }
	assert value == 3.14158

	opt = flag.CommandOption{
		flag:          .float
		name:          'flag'
		default_value: ['1.234']
	}

	opt.parse([''], false) or { panic(err) }
	value = opt.get_float() or { panic(err) }
	assert value == 1.234
}

fn test_if_abbrev_eq_form_parses_with_short_token() {
	mut bool_flag := flag.CommandOption{
		flag:   .bool
		name:   'filename'
		abbrev: 'f'
	}
	bool_flag.parse(['-f=false'], false) or { panic(err) }
	assert !(bool_flag.get_bool() or { panic(err) })

	mut string_flag := flag.CommandOption{
		flag:   .string
		name:   'filename'
		abbrev: 'f'
	}
	rest := string_flag.parse(['-f=x'], false) or { panic(err) }
	assert rest == []
	assert (string_flag.get_string() or { panic(err) }) == 'x'
}

fn test_if_invalid_typed_values_are_rejected() {
	mut int_flag := flag.CommandOption{
		flag: .int
		name: 'count'
	}
	if _ := int_flag.parse(['-count', 'abc'], false) {
		panic('expected an error for a non-numeric int value')
	}

	mut float_flag := flag.CommandOption{
		flag: .float
		name: 'ratio'
	}
	if _ := float_flag.parse(['-ratio', 'x'], false) {
		panic('expected an error for a non-numeric float value')
	}

	mut bool_flag := flag.CommandOption{
		flag: .bool
		name: 'verbose'
	}
	if _ := bool_flag.parse(['-verbose=maybe'], false) {
		panic('expected an error for a non-boolean value')
	}
}

fn test_if_invalid_default_value_is_reported() {
	int_flag := flag.CommandOption{
		flag:          .int
		name:          'count'
		default_value: ['abc']
	}
	if _ := int_flag.get_int() {
		panic('expected an error for a non-numeric default value')
	}

	float_flag := flag.CommandOption{
		flag:          .float
		name:          'ratio'
		default_value: ['x']
	}
	if _ := float_flag.get_float() {
		panic('expected an error for a non-numeric default value')
	}
}

fn test_if_value_flag_does_not_consume_next_flag() {
	mut string_flag := flag.CommandOption{
		flag: .string
		name: 'output'
	}
	if _ := string_flag.parse(['-output', '-verbose'], false) {
		panic('expected an error when the next token is another flag')
	}

	mut int_flag := flag.CommandOption{
		flag: .int
		name: 'count'
	}
	rest := int_flag.parse(['-count', '-5'], false) or { panic(err) }
	assert rest == []
	assert (int_flag.get_int() or { panic(err) }) == -5
}

fn test_if_int_flag_accepts_values_beyond_32_bits() {
	$if x64 || arm64 {
		mut int_flag := flag.CommandOption{
			flag: .int
			name: 'num'
		}
		int_flag.parse(['-num', '99999999999'], false) or { panic(err) }
		assert (int_flag.get_int() or { panic(err) }) == 99999999999

		mut neg_flag := flag.CommandOption{
			flag: .int
			name: 'num'
		}
		rest := neg_flag.parse(['-num', '-3000000000'], false) or { panic(err) }
		assert rest == []
		assert (neg_flag.get_int() or { panic(err) }) == -3000000000

		mut ints_flag := flag.CommandOption{
			flag: .int_array
			name: 'nums'
		}
		ints_flag.parse(['-nums', '4294967296'], false) or { panic(err) }
		assert (ints_flag.get_ints() or { panic(err) }) == [4294967296]
	}
}

fn testsuite_begin() {
	if os.args.len < 2 || os.args[1] != '--required-probe' { return }
	mut root := flag.Command{ name: 'app' }
	root.add_flag(flag.CommandOption{ name: 'config', flag: .string, required: true })
	root.add_flag(flag.CommandOption{ name: 'verbose', flag: .string, global: true })
	root.add_flag(flag.CommandOption{ name: 'token', flag: .string, required: true, global: true })
	root.add_command(flag.Command{ name: 'run', flags: [flag.CommandOption{ name: 'verbose', flag: .bool }], execute: empty_func })
	mut args := ['app']
	args << os.args[2..]
	root.parse(args)
	exit(0)
}

fn test_parent_required_flags_on_subcommand() {
	exe := os.executable()
	missing := os.exec([exe, '--required-probe', 'run', '-token', 't'])
	assert missing.exit_code != 0
	assert missing.output.contains('Flag `config` is required by `app`')
	assert os.exec([exe, '--required-probe', '-config', 'c', 'run', '-token', 't']).exit_code == 0
	assert os.exec([exe, '--required-probe', 'run', '-help']).exit_code == 0
	assert os.exec([exe, '--required-probe', 'help', 'run']).exit_code == 0
}

fn test_local_flag_shadows_parent_global() {
	exe := os.executable()
	result := os.exec([exe, '--required-probe', '-config', 'c', '-verbose', 'high', 'run', '-token',
		't', '-verbose'])
	assert result.exit_code == 0
	help := os.exec([exe, '--required-probe', 'run', '-help'])
	assert help.exit_code == 0
	assert help.output.all_before('Inherited flags:').contains('-verbose')
}

fn test_only_first_positional_can_select_a_subcommand() {
	for args in [['app', '--', '-x', 'run'], ['app', 'file', 'run']] {
		mut cmd := flag.Command{
			name:     'app'
			execute:  empty_func
			commands: [flag.Command{
				name:    'run'
				execute: fn (_ flag.Command) ! {
					assert false
				}
			}]
		}
		cmd.setup()
		cmd.parse(args)
		assert cmd.args == args[args.len - 2..]
	}
}
