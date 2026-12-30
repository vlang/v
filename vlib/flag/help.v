module flag

import term

const base_indent_len = 2
const min_description_indent_len = 20
const spacing = 2

fn help_flag(with_abbrev bool) CommandOption {
	sabbrev := if with_abbrev { 'h' } else { '' }
	return CommandOption{
		flag:        .bool
		name:        'help'
		abbrev:      sabbrev
		description: 'Print help information'
	}
}

fn help_cmd() Command {
	return Command{
		name:        'help'
		usage:       '<command>'
		description: 'Print help information'
		execute:     print_help_for_command
	}
}

// print_help_for_command outputs the help message of `help_cmd`.
pub fn print_help_for_command(cmd Command) ! {
	if cmd.args.len > 0 {
		if sub_cmd := cmd.resolve_sub_command(cmd.args[0]) {
			print(sub_cmd.help_message())
			return
		}
		print('Invalid command: ${cmd.args.join(' ')}')
	} else if cmd.parent != unsafe { nil } {
		print(cmd.parent.help_message())
	}
}

// help_message returns a generated help message as a `string` for the `Command`.
//
// The output is composed of (each section is omitted when empty):
//
//   1. `Usage:` line
//   2. The description, if any
//   3. `Flags:` — flags defined on this command
//   4. `Inherited flags:` — flags propagated from any ancestor via `CommandOption.global`
//   5. One section per sub-command group; the group name is rendered as the
//      user wrote it followed by `:`. Sub-commands without a group go under
//      the default `Commands:` section.
//   6. `Examples:` — `Command.examples` entries, one per line
//   7. `Learn more:` — the multi-line `Command.learn_more` field
pub fn (cmd &Command) help_message() string {
	mut help := ''
	help += 'Usage: ${cmd.full_name()}'
	if cmd.flags.len > 0 {
		help += ' [flags]'
	}
	if cmd.commands.len > 0 {
		help += ' [commands]'
	}
	if cmd.usage.len > 0 {
		help += ' ${cmd.usage}'
	} else {
		for i in 0 .. cmd.required_args {
			help += ' <arg${i}>'
		}
	}
	help += '\n'
	if cmd.description != '' {
		help += '\n${cmd.description}\n'
	}
	abbrev_len, name_len := cmd.help_columns()
	local_flags, inherited_flags := cmd.partition_flags()
	if local_flags.len > 0 {
		help += render_flag_section('Flags', local_flags, abbrev_len, name_len, cmd.posix_mode)
	}
	if inherited_flags.len > 0 {
		help += render_flag_section('Inherited flags', inherited_flags, abbrev_len, name_len,
			cmd.posix_mode)
	}
	if cmd.commands.len > 0 {
		groups, order := group_commands(cmd.commands)
		for idx, key in order {
			title := if key == '' { 'Commands' } else { key }
			help += render_command_section(title, groups[idx], name_len)
		}
	}
	if cmd.examples.len > 0 {
		help += '\nExamples:\n'
		base_indent := ' '.repeat(base_indent_len)
		for line in cmd.examples {
			help += '${base_indent}${line}\n'
		}
	}
	if cmd.learn_more != '' {
		help += '\nLearn more:\n'
		base_indent := ' '.repeat(base_indent_len)
		for line in cmd.learn_more.split_into_lines() {
			help += '${base_indent}${line}\n'
		}
	}
	return help
}

// help_columns computes the abbreviation column width and the name column
// width used by `Flags:`, `Inherited Flags:` and command sections so all
// rows align vertically.
fn (cmd &Command) help_columns() (int, int) {
	mut abbrev_len := 0
	mut name_len := min_description_indent_len
	for opt in cmd.flags {
		if opt.abbrev != '' {
			abbrev_len = max(abbrev_len, opt.abbrev.len + spacing + 1) // + 1 for '-' in front
		}
	}
	prefix_len := if cmd.posix_mode { 2 } else { 1 }
	for opt in cmd.flags {
		name_len = max(name_len, abbrev_len + prefix_len + opt.name.len + spacing)
	}
	for command in cmd.commands {
		name_len = max(name_len, command.display_name().len + spacing)
	}
	return abbrev_len, name_len
}

// partition_flags splits this command's `flags` into two arrays preserving
// declaration order: locally-defined flags first, then flags inherited from
// any ancestor via `CommandOption.global`.
fn (cmd &Command) partition_flags() ([]CommandOption, []CommandOption) {
	inherited_names := cmd.inherited_global_flag_names()
	mut local := []CommandOption{}
	mut inherited := []CommandOption{}
	for opt in cmd.flags {
		if opt.global && opt.name in inherited_names {
			inherited << opt
		} else {
			local << opt
		}
	}
	return local, inherited
}

// inherited_global_flag_names returns the names of flags that any ancestor
// declared with `global = true`. A flag is "inherited" only when an ancestor
// declared it global, never when this command itself defines it.
fn (cmd &Command) inherited_global_flag_names() []string {
	mut names := []string{}
	mut walker := cmd.parent
	for unsafe { walker != nil } {
		for opt in walker.flags {
			if opt.global && opt.name !in names {
				names << opt.name
			}
		}
		walker = walker.parent
	}
	return names
}

// group_commands buckets `commands` by their `group` field, preserving the
// declaration order of both groups and members.
fn group_commands(commands []Command) ([][]Command, []string) {
	mut order := []string{}
	mut groups := [][]Command{}
	for sub in commands {
		key := sub.group
		idx := order.index(key)
		if idx == -1 {
			order << key
			groups << [sub]
		} else {
			groups[idx] << sub
		}
	}
	return groups, order
}

fn render_flag_section(title string, flags []CommandOption, abbrev_len int, name_len int, posix_mode bool) string {
	mut out := '\n${title}:\n'
	prefix := if posix_mode { '--' } else { '-' }
	base_indent := ' '.repeat(base_indent_len)
	for opt in flags {
		mut flag_name := ''
		if opt.abbrev != '' {
			abbrev_indent := ' '.repeat(abbrev_len - opt.abbrev.len - 1) // - 1 for '-' in front
			flag_name = '-${opt.abbrev}${abbrev_indent}${prefix}${opt.name}'
		} else {
			abbrev_indent := ' '.repeat(abbrev_len)
			flag_name = '${abbrev_indent}${prefix}${opt.name}'
		}
		mut required := ''
		if opt.required {
			required = ' (required)'
		}
		description_indent := ' '.repeat(name_len - flag_name.len)
		out += '${base_indent}${flag_name}${description_indent}' +
			pretty_description(opt.description + required, base_indent_len + name_len) + '\n'
	}
	return out
}

fn render_command_section(title string, commands []Command, name_len int) string {
	mut out := '\n${title}:\n'
	base_indent := ' '.repeat(base_indent_len)
	for command in commands {
		command_name := command.display_name()
		description_indent := ' '.repeat(name_len - command_name.len)
		out += '${base_indent}${command_name}${description_indent}' +
			pretty_description(command.description, base_indent_len + name_len) + '\n'
	}
	return out
}

// pretty_description resizes description text depending on terminal width.
// Essentially, smart wrap-around
fn pretty_description(s string, indent_len int) string {
	width, _ := term.get_terminal_size()
	return wrap_description(s, indent_len, width)
}

fn wrap_description(s string, indent_len int, width int) string {
	limit := width - indent_len - 2
	if limit < 1 {
		return s
	}
	mut lines := []string{}
	for line in s.split('\n') {
		mut rest := line.trim_space()
		for rest.len > limit {
			mut end := rest[..limit + 1].last_index(' ') or { limit }
			for end > 0 && (rest[end] & 0xc0) == 0x80 {
				end--
			}
			if end == 0 {
				end = 1
				for end < rest.len && (rest[end] & 0xc0) == 0x80 { end++ }
			}
			lines << rest[..end]
			rest = rest[end..].trim_space()
		}
		lines << rest
	}
	return lines.join('\n' + ' '.repeat(indent_len))
}

fn max(a int, b int) int {
	res := if a > b { a } else { b }
	return res
}
