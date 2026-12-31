# Description

A V module to parse, map and document different command line option flag styles
(as typically found in `os.args`).

`flag.to_struct[T](os.args)!` can map flags into user defined V `struct`s via
compile time reflection.

The module supports several flag "styles" like:

* POSIX short style (`-v`)
* POSIX short style repeats (`-vvvvv`)
* Unix style (`style: .unix`): `--long` strictly for long flags, `-v`, bundled bools
  (`-abc`), attached (`-oapp.out`) or separate (`-o app.out`) short values. A short flag
  whose value is missing is an error, also at the end of a bundle (`-abo`).
  An explicit empty value (`-o ''`) is accepted
* GNU long style (`--long` / `--long=value` / `--long value`)
* Go `flag` module style (`-flag`, `-flag-name`, `-flag=value`, `-flag value` and GNU long)
* V style (`-v`,`-version`)
* V long style (`--v`,`--version`) as supported by `flag.FlagParser`

Its main features are:

- simplicity of usage.
- parses flags like `-f` or `--flag` or `--stuff=things` or `--things stuff`.
- handles bool, int, float and string args.
- can flexibly generate usage information, listing all the declared flags.
- shows default values in `FlagParser` usage output for flags declared with parser defaults.

Use `flag.Command` for subcommands. See [Command trees](#command-trees) below.

# Example

Put the following V code in a file `flags_example.v` and run it with:

```bash
v run flags_example.v -h
```

```v
import flag
import os

@[xdoc: 'My application that does X']
@[footer: 'A footer']
@[version: '1.2.3']
@[name: 'app']
struct Config {
	show_version bool @[short: v; xdoc: 'Show version and exit']
	debug_level  int  @[long: debug; short: d; xdoc: 'Debug level']
	level        f32  @[only: l; xdoc: 'This doc text is overwritten']
	example      string
	square       bool
	show_help    bool   @[long: help; short: h]
	multi        int    @[only: m; repeats]
	wroom        []int  @[short: w]
	ignore_me    string @[ignore]
}

fn main() {
	// Map POSIX and GNU style flags found in `os.args` to fields on struct `T`
	config, no_matches := flag.to_struct[Config](os.args, skip: 1)!

	if no_matches.len > 0 {
		println('The following flags could not be mapped to any fields on the struct: ${no_matches}')
	}

	if config.show_help {
		// Generate and layout (a configurable) documentation for the flags
		documentation := flag.to_doc[Config](
			version: '1.0' // NOTE: this overrides the `@[version: '1.2.3']` struct attribute
			fields:  {
				'level':                    'This is a doc string of the field `level` on struct `Config`'
				'example':                  'This is another doc string'
				'multi':                    'This flag can be repeated'
				'-e, --extra':              'Not on the struct, with documentation (in same format as the others)'
				'-q, --long-flag <string>': 'This is a flag with a long name'
				'square':                   '.____.\n|    |\n|    |\n|____|'
			}
		)!
		println(documentation)
		exit(0)
	}

	dump(config)
}
```

# Usage

The 2 most useful functions in the module is `to_struct[T]()` and `to_doc[T]()`.

## `to_struct[T](...)`

`to_struct[T](input []string, config ParseConfig) !(T, []string)` maps flags found in `input`
to *matching* fields on `T`. The matching is determined via hints that the user can
specify with special field attributes. The matching is done in the following way:

1. Match the flag name with the field name directly (`my_field` matches e.g. `--my-field`).
  * Underscores (`_`) in long field names are converted to `-`.
  * Fields with the attribute `@[ignore]` is ignored.
  * Fields with the attribute `@[only: n]` will only match if the short flag `-n` is provided.
  * Fields with the attribute `@[long: my_name]` will match the flag `--my-name`.
2. Match a field's short identifier, if specified.
  * Use `@[short: n]` for a single-character alias. If the alias is too long,
    `to_struct` reports the invalid alias and the field that declares it.
  * To map a field *solely* to a short flag use `@[only: n]`
  * Short flags that repeats is mapped to fields via the attribute `@[repeats]`

A new instance of `T` is returned with fields assigned with values from any matching
input flags, along with an array of flags that could not be matched.
The user type may be empty or share a name with a type in `flag`, such as `FlagConfig`.
Its fields and defaults remain distinct from the library type.

## using[T](...)

`using[T](defaults T, input []string, config ParseConfig) !(T, []string)` does the same as
`to_struct[T]()` but allows for passing in an existing instance of `T`, making it possible
to preserve existing field values that does not match any flags in `input`.

## `to_doc[T](...)`

`pub fn to_doc[T](dc DocConfig) !string` returns an auto-generated `string` with flag
documentation. The documentation can be tweaked in several ways to suit any special
user needs via the `DocConfig` configuration struct or directly via attributes
on the struct itself and it's fields.

See also `examples/flag_layout_editor.v` for a WYSIWYG editor.

# Sub commands

Due to the nature of how `to_struct[T]` works it is not suited for applications that use
sub commands at first glance. `git` and `v` are examples of command line applications
that uses sub commands e.g.: `v help xyz`, where `help` is the sub command.

To support this "flag" style in your application and still use `to_struct[T]()` you can
simply parse out your sub command prior to mapping any flags.

Try the following example.

Put the following V code in a file `subcmd.v` and run it with:

```bash
v run subcmd.v -h && v run subcmd.v sub -h && v run subcmd.v sub --do-stuff # observe the different outputs.
```

```v
import flag
import os

struct Config {
	show_help bool @[long: help; short: h; xdoc: 'Show version and exit']
}

struct ConfigSub {
	show_help bool @[long: help; short: h; xdoc: 'Show version and exit']
	do_stuff  bool @[xdoc: 'Do stuff']
}

fn main() {
	// Handle sub command `sub` if provided
	if os.args.len > 1 && !os.args[1].starts_with('-') {
		if os.args[1] == 'sub' {
			config_for_sub, _ := flag.to_struct[ConfigSub](os.args, skip: 2)! // NOTE the `skip: 2`
			if config_for_sub.do_stuff {
				println('Working...')
				exit(0)
			}
			if config_for_sub.show_help {
				println(flag.to_doc[ConfigSub](
					description: 'My sub command'
				)!)
				exit(0)
			}
		}
	}

	config, _ := flag.to_struct[Config](os.args, skip: 1)!

	if config.show_help {
		println(flag.to_doc[Config](
			description: 'My application'
		)!)
		exit(0)
	}
}
```

# Other examples

If you want to parse flags in a more function-based manner you can use the `FlagParser` instead.

```v
module main

import os
import flag

fn main() {
	mut fp := flag.new_flag_parser(os.args)
	fp.application('flag_example_tool')
	fp.version('v0.0.1')
	fp.limit_free_args(0, 0)! // comment this, if you expect arbitrary texts after the options
	fp.description('This tool is only designed to show how the flag lib is working')
	fp.skip_executable()
	an_int := fp.int('an_int', 0, 0o123, 'some int to define 0o123 is its default value')
	a_bool := fp.bool('a_bool', 0, false, 'some boolean flag. --a_bool will set it to true.')
	a_float := fp.float('a_float', 0, 1.0, 'some floating point value, by default 1.0 .')
	a_string := fp.string('a_string', `a`, 'no text', 'finally, some text with ' +
		' `-a` as an abbreviation, so you can pass --a_string abc or just -a abc')
	additional_args := fp.finalize() or {
		eprintln(err)
		println(fp.usage())
		return
	}
	println('an_int: ${an_int} | a_bool: ${a_bool} | a_float: ${a_float} | a_string: "${a_string}" ')
	println(additional_args.join_lines())
}
```

When you need to distinguish between "flag not provided" and a falsey/default value,
pass a typed option default. For example,
`fp.bool('a_bool', 0, ?bool(none), '...')` returns `?bool`, and
`fp.string('a_string', 0, ?string(none), '...')` returns `?string`.

A value that does not convert to the type of its flag, like `--an_int abc`,
`--an_int=99999999999999999999`, `--a_float xyz` or `--a_bool=yes`, makes `fp.finalize()`
return an error; `fp.int()`, `fp.float()` and `fp.bool()` return their default for it.

A flag that requires a value reports a missing value in `fp.finalize()` when it appears
at the end of the arguments or immediately before a long flag. This holds even when the
getter for the following long flag runs first. An explicit empty string such as `--output=`
counts as a supplied value.

By default, `fp.finalize()` rejects unknown flags, including unrecognized short flag clusters
such as `-xyz`. A lone `-`, negative numbers and arguments after `--` are positional.
Call `fp.allow_unknown_args()` to pass unrecognized flags through to another parser.

When a flag is given more than once, like `--an_int 1 --an_int 2`, the last value wins.
Use `fp.int_multi()`, `fp.float_multi()` or `fp.string_multi()` to get all the values.

By default, `FlagParser` scans all arguments, allowing flags to appear after positional arguments.
To stop parsing flags at the first non-flag argument (treating everything from that point onward
as positional arguments), call `fp.stop_on_first_non_flag()` after `skip_executable()` and before
defining flags. Pass every spelling of options that require values, for example
`fp.stop_on_first_non_flag('--number', '-n', '--name')`. Other options are treated as booleans;
long and single-letter options accept an optional `true` or `false` value.
The parser fixes the boundary before getters run,
so registering a boolean before a value option gives the same result as the opposite order.
Options after the first positional argument, including a later `--`, remain positional.

## Command trees

Code using the [external cli module](https://github.com/vlang/cli) can keep
`import cli` after `v install cli`. To use the standard library, change
`cli.Command` to `flag.Command` and `cli.Flag` to `flag.CommandOption`.
The existing `flag.Flag` describes a FlagParser entry.

```v
module main

import os
import flag

fn main() {
	mut app := flag.Command{
		name:        'example-app'
		description: 'example-app'
		execute:     fn (cmd flag.Command) ! {
			println('hello app')
			return
		}
		commands:    [
			flag.Command{
				name:    'sub'
				alias:   's'
				execute: fn (cmd flag.Command) ! {
					println('hello subcommand')
					return
				}
			},
		]
	}
	app.setup()
	app.parse(os.args)
}
```

Subcommands can set `alias` to accept a shorter invocation token, for example
`example-app s`.

### Command flags

Flag values are validated against their `FlagType` while parsing: `int` and
`float` flags reject text that is not a number, and a `bool` flag given with
`=` accepts only `true` or `false`. A flag that expects a value does not
consume a following flag as that value; negative numbers stay valid values
for numeric flags. Invalid values are reported as errors instead of silently
becoming zero.

### Help layout

`--help` is generated automatically. Beyond `Usage:`, `Flags:` and `Commands:`
the output picks up extra sections when the relevant `Command` fields are
populated:

- **`Inherited flags:`** — flags inherited from any ancestor through
  `CommandOption.global`. Renders separately from local flags so a sub-command's
  own surface stays readable.
- **Grouped commands** — set `group` on a sub-command to lift it out of
  the default `Commands:` block into a section named after the group.
  The group string is rendered verbatim followed by `:`, so capitalisation
  is the caller's choice. Sub-commands sharing a group keep their
  declaration order.
- **`Examples:`** — set `examples []string` on a `Command`; each entry
  becomes one indented line.
- **`Learn more:`** — set `learn_more string`; newlines split the block
  into separate lines.

Flag descriptions align with command descriptions, including when a long flag precedes a flag
with an abbreviation. Flag declaration order does not change the description column.

Sections that have nothing to render are simply omitted, so existing apps
see no change unless they opt in by setting these fields. See
`examples/cli_groups.v` for a runnable program that exercises all of them.

### Manpage layout

`--man` is generated automatically. The manpage mirrors the help layout: local
and inherited flags, grouped sub-commands, examples and the `learn_more` text
are rendered in their own sections, and sections with nothing to render are
omitted.

Only the first positional argument selects a subcommand. Use `--` to pass
the remaining arguments literally, including names that start with a dash.
Long descriptions wrap to the terminal width when there is room for indentation.

## Independent flag sets

Use `new_flag_set` for Go-style registration before parsing. Pass arguments
without the executable name. Both `-name` and `--name` work, with either
`=value` or a separate value. A bare boolean means true. Use `-verbose=false`
to turn it off. Parsing stops at the first positional argument or `--`.

```v
import flag
import time

mut fs := flag.new_flag_set('fetch', .continue_on_error)
limit := fs.define('limit', 5, 'maximum number of results')
timeout := fs.duration('timeout', time.second, 'request timeout')
fs.parse(['-limit=10', '--timeout', '250ms', 'example.org'])!
assert limit.value == 10
assert timeout.value == 250 * time.millisecond
assert fs.arg(0) == 'example.org'
```

- `define` supports bool, string, int, i64, u32, u64, usize and f64.
  Use `duration` for time values. Use `bind` with a `flag.Value` for an existing
  destination or a custom text decoder. Its `str` method supplies the default.
- `on_flag` calls a fallible callback on every occurrence. Pass true for a boolean switch.
- `set` changes a value programmatically. `lookup` returns its definition.
  `visit` and `visit_all` enumerate set flags and all definitions in name order.
  `nflag` counts distinct flags set. `parsed` records whether parsing was attempted.
- `args`, `arg` and `narg` provide the remaining arguments, one argument and the count.
- Assign `output` and `usage` callbacks to customize diagnostics. `print_defaults` uses
  the first backtick-quoted word in the description as the parameter name.
- With `.continue_on_error`, an undefined `-h` or `-help` prints usage and returns
  `flag.HelpRequested`. Use `.exit_on_error` for exit codes 0 (help) and 2 (errors),
  or `.panic_on_error` to panic.
