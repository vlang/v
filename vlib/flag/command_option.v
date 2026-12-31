module flag

import strconv

pub enum FlagType {
	bool
	int
	float
	string
	// If flag can set multiple time, use array type
	int_array
	float_array
	string_array
}

// CommandOption holds information for a command line opt.
// (flags are also commonly referred to as "options" or "switches")
// These are typically denoted in the shell by a short form `-f` and/or a long form `--flag`
pub struct CommandOption {
pub mut:
	flag FlagType
	// Name of flag
	name string
	// Like short option
	abbrev string
	// Description of flag
	description string
	// If the flag is added to this command and to all subcommands
	global bool
	// If flag is required
	required bool
	// Default value if no value provide by command line
	default_value []string = []
mut:
	// Set true if flag found.
	found bool
	// Value of flag
	value []string = []
}

// get_all_found returns an array of all `CommandOption`s found in the command parameters.
pub fn (flags []CommandOption) get_all_found() []CommandOption {
	return flags.filter(it.found)
}

// get_bool returns `true` if the flag is set.
// get_bool returns an error if the `FlagType` is not boolean.
pub fn (opt &CommandOption) get_bool() !bool {
	if opt.flag != .bool {
		return error('${opt.name}: Invalid flag type `${opt.flag}`, expected `bool`')
	}

	val := opt.get_value_or_default_value()

	return val.len > 0 && val[0] == 'true'
}

// get_bool returns `true` if the flag specified in `name` is set.
// get_bool returns an error if the `FlagType` is not boolean.
pub fn (flags []CommandOption) get_bool(name string) !bool {
	opt := flags.get(name)!
	return opt.get_bool()
}

// get_int returns the `int` value argument of the opt.
// get_int returns an error if the `FlagType` is not integer or if the value
// cannot be parsed as an integer.
pub fn (opt &CommandOption) get_int() !int {
	if opt.flag != .int {
		return error('${opt.name}: Invalid flag type `${opt.flag}`, expected `int`')
	}

	val := opt.get_value_or_default_value()

	if val.len == 0 {
		return 0
	} else {
		return opt.int_from(val[0])
	}
}

// get_ints returns the array of `int` value argument of the flag specified in `name`.
// get_ints returns an error if the `FlagType` is not integer.
pub fn (opt &CommandOption) get_ints() ![]int {
	if opt.flag != .int_array {
		return error('${opt.name}: Invalid flag type `${opt.flag}`, expected `int_array`')
	}

	val := opt.get_value_or_default_value()

	if val.len == 0 {
		return []int{}
	} else {
		mut values := []int{}

		for f in val {
			values << opt.int_from(f)!
		}

		return values
	}
}

// get_int returns the `int` value argument of the flag specified in `name`.
// get_int returns an error if the `FlagType` is not integer.
pub fn (flags []CommandOption) get_int(name string) !int {
	opt := flags.get(name)!
	return opt.get_int()
}

// get_ints returns the array of `int` value argument of the flag specified in `name`.
// get_ints returns an error if the `FlagType` is not integer.
pub fn (flags []CommandOption) get_ints(name string) ![]int {
	opt := flags.get(name)!
	return opt.get_ints()
}

// get_float returns the `f64` value argument of the opt.
// get_float returns an error if the `FlagType` is not floating point or if
// the value cannot be parsed as a float.
pub fn (opt &CommandOption) get_float() !f64 {
	if opt.flag != .float {
		return error('${opt.name}: Invalid flag type `${opt.flag}`, expected `float`')
	}

	val := opt.get_value_or_default_value()

	if val.len == 0 {
		return 0.0
	} else {
		return opt.float_from(val[0])
	}
}

// get_floats returns the `f64` value argument of the opt.
// get_floats returns an error if the `FlagType` is not floating point.
pub fn (opt &CommandOption) get_floats() ![]f64 {
	if opt.flag != .float_array {
		return error('${opt.name}: Invalid flag type `${opt.flag}`, expected `float_array`')
	}

	val := opt.get_value_or_default_value()

	if val.len == 0 {
		return []f64{}
	} else {
		mut values := []f64{}

		for f in val {
			values << opt.float_from(f)!
		}

		return values
	}
}

// get_float returns the `f64` value argument of the flag specified in `name`.
// get_float returns an error if the `FlagType` is not floating point.
pub fn (flags []CommandOption) get_float(name string) !f64 {
	opt := flags.get(name)!
	return opt.get_float()
}

// get_floats returns the array of `f64` value argument of the flag specified in `name`.
// get_floats returns an error if the `FlagType` is not floating point.
pub fn (flags []CommandOption) get_floats(name string) ![]f64 {
	opt := flags.get(name)!
	return opt.get_floats()
}

// get_string returns the `string` value argument of the opt.
// get_string returns an error if the `FlagType` is not string.
pub fn (opt &CommandOption) get_string() !string {
	if opt.flag != .string {
		return error('${opt.name}: Invalid flag type `${opt.flag}`, expected `string`')
	}

	val := opt.get_value_or_default_value()

	if val.len == 0 {
		return ''
	} else {
		return val[0]
	}
}

// get_strings returns the array of `string` value argument of the opt.
// get_strings returns an error if the `FlagType` is not string.
pub fn (opt &CommandOption) get_strings() ![]string {
	if opt.flag != .string_array {
		return error('${opt.name}: Invalid flag type `${opt.flag}`, expected `string_array`')
	}

	val := opt.get_value_or_default_value()

	if val.len == 0 {
		return []string{}
	} else {
		return val
	}
}

// get_string returns the `string` value argument of the flag specified in `name`.
// get_string returns an error if the `FlagType` is not string.
pub fn (flags []CommandOption) get_string(name string) !string {
	opt := flags.get(name)!
	return opt.get_string()
}

// get_strings returns the `string` value argument of the flag specified in `name`.
// get_strings returns an error if the `FlagType` is not string.
pub fn (flags []CommandOption) get_strings(name string) ![]string {
	opt := flags.get(name)!
	return opt.get_strings()
}

// parse parses flag values from arguments and return an array of arguments with all consumed elements removed.
pub fn (mut opt CommandOption) parse(args []string, posix_mode bool) ![]string {
	return match true {
		!opt.matches(args[0], posix_mode) {
			args
		}
		opt.flag == .bool {
			opt.parse_bool(args)!
		}
		opt.value.len > 0 && opt.flag !in [.int_array, .float_array, .string_array] {
			error('The argument `${opt.name}` accept only one value!')
		}
		else {
			opt.parse_raw(args)!
		}
	}
}

// matches returns `true` if first arg in `args` matches this opt.
fn (mut opt CommandOption) matches(arg string, posix_mode bool) bool {
	prefix := if posix_mode { '--' } else { '-' }
	return (opt.name != '' && arg == '${prefix}${opt.name}')
		|| (opt.name != '' && arg.starts_with('${prefix}${opt.name}='))
		|| (opt.abbrev != '' && arg == '-${opt.abbrev}')
		|| (opt.abbrev != '' && arg.starts_with('-${opt.abbrev}='))
}

fn (mut opt CommandOption) parse_raw(args []string) ![]string {
	if args[0].contains('=') {
		// split at the first '=' only, so that values like `a=b` are kept whole
		value := args[0].all_after('=')
		opt.validate_value(value)!
		opt.value << value
		return args[1..]
	} else if args.len >= 2 {
		if opt.next_arg_is_flag(args[1]) {
			return error('Missing argument for `${opt.name}`')
		}
		opt.validate_value(args[1])!
		opt.value << args[1]
		return args[2..]
	}
	return error('Missing argument for `${opt.name}`')
}

fn (mut opt CommandOption) parse_bool(args []string) ![]string {
	if args[0].contains('=') {
		value := args[0].split('=')[1]
		opt.validate_value(value)!
		opt.value = [value]
		return args[1..]
	} else if args.len >= 2 {
		if args[1] in ['true', 'false'] {
			opt.value = [args[1]]
			return args[2..]
		}
	}
	// In fact bool cannot be multiple
	opt.value = ['true']
	return args[1..]
}

// next_arg_is_flag reports whether `arg` is another flag rather than a value
// for this one. Negative numbers stay valid values for numeric flags.
fn (opt &CommandOption) next_arg_is_flag(arg string) bool {
	if !arg.starts_with('-') || arg == '-' {
		return false
	}
	match opt.flag {
		.int, .int_array {
			opt.int_from(arg) or { return true }
			return false
		}
		.float, .float_array {
			strconv.atof64(arg) or { return true }
			return false
		}
		else {
			return true
		}
	}
}

// validate_value checks that `value` can be converted to the flag's type.
fn (opt &CommandOption) validate_value(value string) ! {
	match opt.flag {
		.int, .int_array {
			opt.int_from(value)!
		}
		.float, .float_array {
			opt.float_from(value)!
		}
		.bool {
			if value !in ['true', 'false'] {
				return error('${opt.name}: Invalid value `${value}`, expected `bool`')
			}
		}
		else {}
	}
}

// int_from parses `value` as a base 10 `int`, using the full width of `int`
// on the target (64 bits on 64-bit targets).
fn (opt &CommandOption) int_from(value string) !int {
	n := strconv.atoi64(value) or {
		return error('${opt.name}: Invalid value `${value}`, expected `int`')
	}
	if n < i64(min_int) || n > i64(max_int) {
		return error('${opt.name}: Invalid value `${value}`, expected `int`')
	}
	return int(n)
}

fn (opt &CommandOption) float_from(value string) !f64 {
	return strconv.atof64(value) or {
		return error('${opt.name}: Invalid value `${value}`, expected `float`')
	}
}

// get returns the `CommandOption` matching `name` or an error
// if it can't be found.
fn (flags []CommandOption) get(name string) !CommandOption {
	for opt in flags {
		if opt.name == name {
			return opt
		}
	}
	return error('Flag `${name}` not found in ${flags}')
}

fn (flags []CommandOption) contains(name string) bool {
	for opt in flags {
		if opt.name == name || opt.abbrev == name {
			return true
		}
	}
	return false
}

// Check if value is set by command line option. If not, return default value.
fn (opt &CommandOption) get_value_or_default_value() []string {
	if opt.value.len == 0 && opt.default_value.len > 0 {
		// If default value is set and no value provide, use default value.
		return opt.default_value
	} else {
		return opt.value
	}
}
