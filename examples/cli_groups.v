// This example demonstrates the `vlib/flag` features that show up automatically
// in `--help` when you populate the optional `group`, `examples` and
// `learn_more` fields of `Command`. No opt-in is required — leaving any of
// them empty simply skips the corresponding section.
//
// Compile from the V repo root:
//   v -o tasky examples/cli_groups.v
//
// Try it out:
//   ./tasky --help          # root help with grouped commands and examples
//   ./tasky issue --help    # sub-command help with INHERITED FLAGS
//   ./tasky issue list -v
//   ./tasky version
module main

import flag
import os

fn main() {
	mut app := flag.Command{
		name:        'tasky'
		description: 'A tiny issue tracker CLI'
		version:     '0.1.0'
		posix_mode:  true
		examples:    [
			'\$ tasky issue list',
			'\$ tasky issue create --title "Fix CI"',
			'\$ tasky config get editor',
		]
		learn_more:  'Use `tasky <command> --help` for details about a command.\nDocumentation lives at https://example.test/tasky'
	}
	app.add_flag(flag.CommandOption{
		flag:        .string
		name:        'config'
		abbrev:      'c'
		description: 'Path to a tasky config file'
		global:      true
	})
	app.add_command(issue_command())
	app.add_command(config_command())
	app.setup()
	app.parse(os.args)
}

fn issue_command() flag.Command {
	return flag.Command{
		name:        'issue'
		description: 'Work with issues'
		group:       'Core commands'
		commands:    [
			flag.Command{
				name:        'list'
				description: 'List open issues'
				execute:     issue_list
				flags:       [
					flag.CommandOption{
						flag:        .bool
						name:        'verbose'
						abbrev:      'v'
						description: 'Show issue bodies in addition to titles'
					},
				]
			},
			flag.Command{
				name:        'create'
				description: 'Create a new issue'
				execute:     issue_create
				flags:       [
					flag.CommandOption{
						flag:        .string
						name:        'title'
						abbrev:      't'
						description: 'Title of the issue to create'
						required:    true
					},
				]
			},
		]
	}
}

fn config_command() flag.Command {
	return flag.Command{
		name:        'config'
		description: 'Read or write tasky settings'
		group:       'Additional commands'
		commands:    [
			flag.Command{
				name:          'get'
				description:   'Print the value of a config key'
				usage:         '<key>'
				required_args: 1
				execute:       config_get
			},
			flag.Command{
				name:          'set'
				description:   'Update a config key'
				usage:         '<key> <value>'
				required_args: 2
				execute:       config_set
			},
		]
	}
}

fn issue_list(cmd flag.Command) ! {
	verbose := cmd.flags.get_bool('verbose') or { false }
	println('Listing issues (verbose=${verbose})')
}

fn issue_create(cmd flag.Command) ! {
	title := cmd.flags.get_string('title')!
	println('Created issue: ${title}')
}

fn config_get(cmd flag.Command) ! {
	println('config get ${cmd.args[0]}')
}

fn config_set(cmd flag.Command) ! {
	println('config set ${cmd.args[0]} = ${cmd.args[1]}')
}
