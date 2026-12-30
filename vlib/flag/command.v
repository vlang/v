module flag

import term

type FnCommandCallback = fn (cmd Command) !

// str returns the `string` representation of the callback.
pub fn (f FnCommandCallback) str() string {
	return 'FnCommandCallback=>' + ptr_str(f)
}

// Command is a structured representation of a single command or chain of commands.
pub struct Command {
pub mut:
	name            string
	alias           string
	usage           string
	description     string
	man_description string
	version         string
	// group is the section title under which `--help` lists this sub-command
	// in its parent's command listing. Empty falls back to the default
	// `Commands:` section. The string is rendered verbatim followed by `:`
	// — capitalisation is the caller's responsibility. Groups appear in the
	// order their first member is declared, which can interact with
	// `sort_commands` (sorting may change which member of each group comes
	// first, hence which group is listed first).
	group string
	// examples lists invocations rendered under `Examples:` by `--help`.
	// Each entry is one line; a leading `$` is conventional but not required.
	examples []string
	// learn_more is rendered under the `Learn more:` section by `--help`.
	// Newlines split the block into separate lines.
	learn_more    string
	pre_execute   FnCommandCallback = unsafe { nil }
	execute       FnCommandCallback = unsafe { nil }
	post_execute  FnCommandCallback = unsafe { nil }
	disable_flags bool
	sort_flags    bool
	sort_commands bool
	parent        &Command = unsafe { nil }
	commands      []Command
	flags         []CommandOption
	required_args int
	args          []string
	posix_mode    bool
	defaults      struct {
	pub:
		help    Defaults = true
		man     Defaults = true
		version Defaults = true
	mut:
		parsed struct {
		mut:
			help    CommandFlag
			version CommandFlag
			man     CommandFlag
		}
	}
}

pub struct CommandFlag {
pub mut:
	command bool = true
	flag    bool = true
}

type Defaults = CommandFlag | bool

// str returns the `string` representation of the `Command`.
pub fn (cmd &Command) str() string {
	mut res := []string{}
	res << 'Command{'
	res << '\tname: "${cmd.name}"'
	res << '\talias: "${cmd.alias}"'
	res << '\tusage: "${cmd.usage}"'
	res << '\tversion: "${cmd.version}"'
	res << '\tdescription: "${cmd.description}"'
	res << '\tman_description: "${cmd.man_description}"'
	res << '\tgroup: "${cmd.group}"'
	res << '\texamples: ${cmd.examples}'
	res << '\tlearn_more: "${cmd.learn_more}"'
	res << '\tdisable_flags: ${cmd.disable_flags}'
	res << '\tsort_flags: ${cmd.sort_flags}'
	res << '\tsort_commands: ${cmd.sort_commands}'
	res << '\tcb execute: ${cmd.execute}'
	res << '\tcb pre_execute: ${cmd.pre_execute}'
	res << '\tcb post_execute: ${cmd.post_execute}'
	if unsafe { cmd.parent == 0 } {
		res << '	parent: &Command(0)'
	} else {
		res << '\tparent: &Command{${cmd.parent.name} ...}'
	}
	res << '\tcommands: ${cmd.commands}'
	res << '\tflags: ${cmd.flags}'
	res << '\trequired_args: ${cmd.required_args}'
	res << '\targs: ${cmd.args}'
	res << '\tposix_mode: ${cmd.posix_mode}'
	match cmd.defaults.help {
		bool {
			res << '\tdefaults.help: ${cmd.defaults.help}'
		}
		CommandFlag {
			res << '\tdefaults.help.command: ${cmd.defaults.help.command}'
			res << '\tdefaults.help.flag: ${cmd.defaults.help.flag}'
		}
	}

	match cmd.defaults.man {
		bool {
			res << '\tdefaults.man: ${cmd.defaults.man}'
		}
		CommandFlag {
			res << '\tdefaults.man.command: ${cmd.defaults.man.command}'
			res << '\tdefaults.man.flag: ${cmd.defaults.man.flag}'
		}
	}

	match cmd.defaults.version {
		bool {
			res << '\tdefaults.version: ${cmd.defaults.version}'
		}
		CommandFlag {
			res << '\tdefaults.version.command: ${cmd.defaults.version.command}'
			res << '\tdefaults.version.flag: ${cmd.defaults.version.flag}'
		}
	}

	res << '}'
	return res.join('\n')
}

// is_root returns `true` if this `Command` has no parents.
pub fn (cmd &Command) is_root() bool {
	return isnil(cmd.parent)
}

// root returns the root `Command` of the command chain.
pub fn (cmd &Command) root() Command {
	if cmd.is_root() {
		return *cmd
	}
	return cmd.parent.root()
}

// full_name returns the full `string` representation of all commands int the chain.
pub fn (cmd &Command) full_name() string {
	if cmd.is_root() {
		return cmd.name
	}
	return cmd.parent.full_name() + ' ${cmd.name}'
}

// add_commands adds the `commands` array of `Command`s as sub-commands.
pub fn (mut cmd Command) add_commands(commands []Command) {
	for command in commands {
		cmd.add_command(command)
	}
}

// add_command adds `command` as a sub-command of this `Command`.
pub fn (mut cmd Command) add_command(command Command) {
	mut subcmd := command
	for existing in cmd.commands {
		if existing.name == subcmd.name {
			eprintln_exit('Command with the name `${subcmd.name}` already exists')
		}
		if existing.alias != '' && existing.alias == subcmd.name {
			eprintln_exit('Command with the name `${subcmd.name}` already exists as an alias')
		}
		if subcmd.alias != '' && existing.matches(subcmd.alias) {
			eprintln_exit('Command alias `${subcmd.alias}` already exists')
		}
	}
	subcmd.parent = unsafe { cmd }
	cmd.commands << subcmd
}

// setup ensures that all sub-commands of this `Command` is linked as a chain.
pub fn (mut cmd Command) setup() {
	for mut subcmd in cmd.commands {
		subcmd.parent = unsafe { cmd }
		subcmd.posix_mode = cmd.posix_mode
		subcmd.setup()
	}
}

// add_flags adds the array `flags` to this `Command`.
pub fn (mut cmd Command) add_flags(flags []CommandOption) {
	for opt in flags {
		cmd.add_flag(opt)
	}
}

// add_flag adds `flag` to this `Command`.
pub fn (mut cmd Command) add_flag(opt CommandOption) {
	if cmd.flags.contains(opt.name) {
		eprintln_exit('Flag with the name `${opt.name}` already exists')
	}
	cmd.flags << opt
}

// TODO: remove deprecated `disable_<>` switches after deprecation period.
fn (mut cmd Command) parse_defaults() {
	// Help
	if cmd.defaults.help is bool {
		cmd.defaults.parsed.help.flag = cmd.defaults.help
		cmd.defaults.parsed.help.command = cmd.defaults.help
	} else if cmd.defaults.help is CommandFlag {
		cmd.defaults.parsed.help.flag = cmd.defaults.help.flag
		cmd.defaults.parsed.help.command = cmd.defaults.help.command
	}
	// Version
	if cmd.defaults.version is bool {
		cmd.defaults.parsed.version.flag = cmd.defaults.version
		cmd.defaults.parsed.version.command = cmd.defaults.version
	} else if cmd.defaults.version is CommandFlag {
		cmd.defaults.parsed.version.flag = cmd.defaults.version.flag
		cmd.defaults.parsed.version.command = cmd.defaults.version.command
	}
	// Man
	if cmd.defaults.man is bool {
		cmd.defaults.parsed.man.flag = cmd.defaults.man
		cmd.defaults.parsed.man.command = cmd.defaults.man
	} else if cmd.defaults.man is CommandFlag {
		cmd.defaults.parsed.man.flag = cmd.defaults.man.flag
		cmd.defaults.parsed.man.command = cmd.defaults.man.command
	}
	// Add Flags
	if !cmd.disable_flags {
		cmd.add_default_flags()
	}
	// Add Commands
	cmd.add_default_commands()
}

// parse parses command arguments and checks required flags along the selected command path.
// Local flags shadow same-named globals. Required shadowed flags belong before the subcommand.
pub fn (mut cmd Command) parse(args []string) {
	// Some callers supply an empty executable slot before the root name.
	if args.len > 1 && args[0] == '' && args[1] == cmd.name {
		cmd.parse_path(args[1..], [])
		return
	}
	cmd.parse_path(args, [])
}

fn (mut cmd Command) parse_path(args []string, required []string) {
	cmd.parse_defaults()
	if cmd.sort_flags {
		cmd.flags.sort(a.name < b.name)
	}
	if cmd.sort_commands {
		cmd.commands.sort(a.name < b.name)
	}
	cmd.args = if args.len > 0 { args[1..] } else { []string{} }
	if !cmd.disable_flags {
		cmd.parse_flags()
	}
	end_options := !cmd.disable_flags && cmd.args.len > 0 && cmd.args[0] == '--'
	if end_options {
		cmd.args = cmd.args[1..]
	}
	cmd.parse_commands(required, !end_options)
}

// add_default_flags adds the commonly used `-h`/`--help`, `--man`,  and
// `-v`/`--version` flags to the `Command`.
fn (mut cmd Command) add_default_flags() {
	if cmd.defaults.parsed.help.flag && !cmd.flags.contains('help') {
		use_help_abbrev := !cmd.flags.contains('h') && cmd.posix_mode
		cmd.add_flag(help_flag(use_help_abbrev))
	}
	if cmd.defaults.parsed.version.flag && cmd.version != '' && !cmd.flags.contains('version') {
		use_version_abbrev := !cmd.flags.contains('v') && cmd.posix_mode
		cmd.add_flag(version_flag(use_version_abbrev))
	}
	if cmd.defaults.parsed.man.flag && !cmd.flags.contains('man') {
		cmd.add_flag(man_flag())
	}
}

// add_default_commands adds the command functions of the commonly
// used `help`, `man`, and `version` subcommands to the `Command`.
fn (mut cmd Command) add_default_commands() {
	if cmd.defaults.parsed.help.command && !cmd.commands.contains('help') && cmd.is_root() {
		cmd.add_command(help_cmd())
	}
	if cmd.defaults.parsed.version.command && cmd.version != '' && !cmd.commands.contains('version') {
		cmd.add_command(version_cmd())
	}
	if cmd.defaults.parsed.man.command && !cmd.commands.contains('man') && cmd.is_root() {
		cmd.add_command(man_cmd())
	}
}

fn (mut cmd Command) parse_flags() {
	for cmd.args.len > 0 {
		if cmd.args[0] in ['-', '--'] || !cmd.args[0].starts_with('-') {
			return
		}
		mut found := false
		for mut opt in cmd.flags {
			if opt.matches(cmd.args[0], cmd.posix_mode) {
				found = true
				opt.found = true
				// Eat flag and its values, continue with reduced args.
				cmd.args = opt.parse(cmd.args, cmd.posix_mode) or {
					eprintln_exit('Failed to parse flag `${cmd.args[0]}`: ${err}')
				}
				break
			}
		}
		if !found {
			eprintln_exit('Command `${cmd.name}` has no flag `${cmd.args[0]}`')
		}
	}
}

fn (mut cmd Command) parse_commands(parent_required []string, allow_subcommand bool) {
	cmd.check_help_flag()
	cmd.check_version_flag()
	cmd.check_man_flag()
	if allow_subcommand && cmd.args.len > 0 {
		arg := cmd.args[0]
		for j in 0 .. cmd.commands.len {
			mut command := cmd.commands[j]
			if command.matches(arg) {
				mut required := parent_required.clone()
				for opt in cmd.flags {
					if opt.global && !command.flags.contains(opt.name) {
						command.add_flag(opt)
						continue
					}
					if opt.required && opt.value.len == 0 {
						required << 'Flag `${opt.name}` is required by `${cmd.full_name()}`'
					}
				}
				command.parse_path(cmd.args, required)
				return
			}
		}
	}
	if cmd.is_root() && isnil(cmd.execute) {
		if cmd.defaults.parsed.help.command {
			cmd.execute_help()
			return
		}
	}
	// Help, version and man commands can run without application flags.
	builtin_command := cmd.execute == print_help_for_command
		|| cmd.execute == print_version_for_command || cmd.execute == print_manpage_for_command
	if !builtin_command && parent_required.len > 0 {
		eprintln_exit(parent_required[0])
	}
	// if no further command was found, execute current command
	if cmd.required_args > 0 {
		if cmd.required_args > cmd.args.len {
			descriptor := if cmd.required_args == 1 { 'argument' } else { 'arguments' }
			eprintln_exit('Command `${cmd.name}` needs at least ${cmd.required_args} ${descriptor}')
		}
	}
	if !builtin_command {
		cmd.check_required_flags()
	}

	cmd.handle_cb(cmd.pre_execute, 'preexecution')
	cmd.handle_cb(cmd.execute, 'execution')
	cmd.handle_cb(cmd.post_execute, 'postexecution')
}

fn (cmd &Command) display_name() string {
	if cmd.alias == '' {
		return cmd.name
	}
	return '${cmd.name} (${cmd.alias})'
}

fn (cmd &Command) matches(token string) bool {
	return cmd.name == token || (cmd.alias != '' && cmd.alias == token)
}

// resolve_sub_command finds the sub-command called `name` in this command or
// in one of its ancestors. The default `help`, `man` and `version` commands
// are sub-commands themselves, so the command the user names is usually a
// sibling and not one of their own children.
fn (cmd &Command) resolve_sub_command(name string) ?Command {
	for sub in cmd.commands {
		if sub.matches(name) {
			return sub
		}
	}
	mut walker := cmd.parent
	for unsafe { walker != nil } {
		for sub in walker.commands {
			if sub.matches(name) {
				return sub
			}
		}
		walker = walker.parent
	}
	return none
}

fn (mut cmd Command) handle_cb(cb FnCommandCallback, label string) {
	if !isnil(cb) {
		cb(*cmd) or {
			label_message := term.ecolorize(term.bright_red, 'cli ${label} error:')
			eprintln_exit('${label_message} ${err}')
		}
	}
}

fn (cmd &Command) check_help_flag() {
	if cmd.defaults.parsed.help.flag && cmd.flags.contains('help') {
		help_enabled :=
			cmd.flags.get_bool('help') or { return } // ignore error and handle command normally
		if help_enabled {
			cmd.execute_help()
			exit(0)
		}
	}
}

fn (cmd &Command) check_man_flag() {
	if cmd.defaults.parsed.man.flag && cmd.flags.contains('man') {
		man_enabled :=
			cmd.flags.get_bool('man') or { return } // ignore error and handle command normally
		if man_enabled {
			cmd.execute_man()
			exit(0)
		}
	}
}

fn (cmd &Command) check_version_flag() {
	if cmd.defaults.parsed.version.flag && cmd.version != '' && cmd.flags.contains('version') {
		version_enabled :=
			cmd.flags.get_bool('version') or { return } // ignore error and handle command normally
		if version_enabled {
			print_version_for_command(cmd) or { panic(err) }
			exit(0)
		}
	}
}

fn (cmd &Command) check_required_flags() {
	for opt in cmd.flags {
		if opt.required && opt.value.len == 0 {
			full_name := cmd.full_name()
			eprintln_exit('Flag `${opt.name}` is required by `${full_name}`')
		}
	}
}

// execute_help executes the callback registered for the `-h`/`--help` flag option.
pub fn (cmd &Command) execute_help() {
	if cmd.commands.contains('help') {
		sub := cmd.commands.get('help') or { return } // ignore error and handle command normally
		if !isnil(sub.execute) {
			sub.execute(sub) or { panic(err) }
			return
		}
	}
	print(cmd.help_message())
}

// execute_man executes the callback registered for the `-man` flag option.
pub fn (cmd &Command) execute_man() {
	if cmd.commands.contains('man') {
		sub := cmd.commands.get('man') or { return }
		sub.execute(sub) or { panic(err) }
	} else {
		print(cmd.manpage())
	}
}

fn (cmds []Command) get(name string) !Command {
	for cmd in cmds {
		if cmd.name == name {
			return cmd
		}
	}
	return error('Command `${name}` not found in ${cmds}')
}

fn (cmds []Command) contains(name string) bool {
	for cmd in cmds {
		if cmd.name == name {
			return true
		}
	}
	return false
}

@[noreturn]
fn eprintln_exit(message string) {
	eprintln(message)
	exit(1)
}
