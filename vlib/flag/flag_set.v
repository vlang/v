module flag

import time
import strconv

// ErrorHandling controls how FlagSet.parse reports errors.
pub enum ErrorHandling {
	continue_on_error
	exit_on_error
	panic_on_error
}

// HelpRequested signals an implicit -h or -help request.
pub struct HelpRequested {
	Error
}

fn (e HelpRequested) msg() string {
	return 'help requested'
}

// Value lets callers bind a flag to a custom text decoder.
pub interface Value {
	str() string
mut:
	set(text string) !
}

// TypedValue holds a flag's current value across calls to parse and set.
@[heap]
pub struct TypedValue[T] {
pub mut:
	value T
}

// str returns the current value as text.
pub fn (v TypedValue[T]) str() string {
	return v.value.str()
}

// set decodes a command line value without modifying the destination on error.
pub fn (mut v TypedValue[T]) set(text string) ! {
	$if T is bool {
		v.value = strconv.parse_bool(text)!
	} $else $if T is string {
		v.value = text
	} $else $if T is f64 {
		v.value = strconv.atof64(text)!
	} $else $if T is u64 || T is u32 || T is usize {
		v.value = T(strconv.parse_uint(text, 0, int(sizeof(T)) * 8)!)
	} $else $if T is int || T is i64 {
		v.value = T(strconv.parse_int(text, 0, int(sizeof(T)) * 8)!)
	} $else {
		$compile_error('use FlagSet.bind for custom flag values')
	}
}

// DurationValue holds a duration parsed with time.parse_duration.
@[heap]
pub struct DurationValue {
pub mut:
	value time.Duration
}

// str formats the duration with its units.
pub fn (v DurationValue) str() string {
	return v.value.str()
}

// set parses a duration including its unit.
pub fn (mut v DurationValue) set(text string) ! {
	v.value = time.parse_duration(text)!
}

// duration registers a duration and returns its destination.
pub fn (mut fs FlagSet) duration(name string, initial time.Duration, usage string) &DurationValue {
	mut dest := &DurationValue{ value: initial }
	fs.bind(name, usage, mut dest, false, 'duration')
	return dest
}

struct CallbackValue {
	call fn (string) ! @[required]
}

fn (v CallbackValue) str() string {
	return ''
}

fn (mut v CallbackValue) set(text string) ! {
	v.call(text)!
}

// Definition describes a registered flag and its initial and current values.
pub struct Definition {
pub:
	name          string
	usage         string
	default_value string
	is_bool       bool
	type_name     string
pub mut:
	value Value @[required]
}

// FlagSet groups independent definitions and tracks explicitly set flags.
pub struct FlagSet {
pub:
	name           string
	error_handling ErrorHandling
pub mut:
	output fn (string)   = eprint
	usage  fn (&FlagSet) = default_usage
mut:
	definitions map[string]&Definition
	actual      map[string]bool
	remaining   []string
	did_parse   bool
}

// new_flag_set constructs an independent parser. Its input excludes the program name.
pub fn new_flag_set(name string, handling ErrorHandling) &FlagSet {
	return &FlagSet{ name: name, error_handling: handling }
}

// define registers a built-in value and returns its typed destination.
pub fn (mut fs FlagSet) define[T](name string, initial T, usage string) &TypedValue[T] {
	mut dest := &TypedValue[T]{ value: initial }
	fs.bind(name, usage, mut dest, T.name == 'bool', T.name)
	return dest
}

// bind registers an existing destination. Boolean flags accept a bare name.
pub fn (mut fs FlagSet) bind(name string, usage string, mut dest Value, is_bool bool, type_name string) {
	if name == '' || name.starts_with('-') || name.contains('=') || name in fs.definitions {
		panic('invalid or duplicate flag name: ${name}')
	}
	fs.definitions[name] = &Definition{
		name:          name
		usage:         usage
		default_value: dest.str()
		is_bool:       is_bool
		type_name:     type_name
		value:         dest
	}
}

// on_flag invokes callback for every occurrence, including repeats.
pub fn (mut fs FlagSet) on_flag(name string, usage string, is_bool bool, callback fn (string) !) {
	mut dest := &CallbackValue{ call: callback }
	fs.bind(name, usage, mut dest, is_bool, if is_bool { 'bool' } else { 'value' })
}

// lookup returns the definition for name, if registered.
pub fn (fs &FlagSet) lookup(name string) ?&Definition {
	return fs.definitions[name] or { return none }
}

// set assigns a value programmatically and records the flag on success.
pub fn (mut fs FlagSet) set(name string, text string) ! {
	mut def := fs.definitions[name] or { return error('unknown flag: -${name}') }
	def.value.set(text) or { return error('invalid value "${text}" for -${name}: ${err}') }
	fs.actual[name] = true
}

// visit calls visitor for each explicitly set flag in name order.
pub fn (fs &FlagSet) visit(visitor fn (&Definition)) {
	for name in fs.actual.keys().sorted() {
		visitor(fs.definitions[name] or { continue })
	}
}

// visit_all calls visitor for every registered flag in name order.
pub fn (fs &FlagSet) visit_all(visitor fn (&Definition)) {
	for name in fs.definitions.keys().sorted() {
		visitor(fs.definitions[name] or { continue })
	}
}

// nflag counts distinct flags set successfully.
pub fn (fs &FlagSet) nflag() int {
	return fs.actual.len
}

// parsed reports whether parse has been called.
pub fn (fs &FlagSet) parsed() bool {
	return fs.did_parse
}

// args returns the unparsed arguments.
pub fn (fs &FlagSet) args() []string {
	return fs.remaining
}

// narg counts unparsed arguments.
pub fn (fs &FlagSet) narg() int {
	return fs.remaining.len
}

// arg returns an argument or the empty string for an out-of-range index.
pub fn (fs &FlagSet) arg(index int) string {
	return fs.remaining[index] or { '' }
}

// unquote_usage extracts the first backtick-delimited parameter name from usage.
pub fn unquote_usage(def &Definition) (string, string) {
	first := def.usage.index('`') or { -1 }
	if first >= 0 {
		tail := def.usage[first + 1..]
		if end := tail.index('`') {
			return tail[..end], def.usage[..first] + tail[..end] + tail[end + 1..]
		}
	}
	return if def.is_bool { '' } else { def.type_name }, def.usage
}

// print_defaults writes the sorted definitions to the configured output.
pub fn (fs &FlagSet) print_defaults() {
	for name in fs.definitions.keys().sorted() {
		def := fs.definitions[name] or { continue }
		param, usage := unquote_usage(def)
		label := if param == '' { name } else { '${name} ${param}' }
		initial := def.default_value
		suffix := if initial == '' || (def.is_bool && initial == 'false')
			|| (def.type_name != 'string' && initial in ['0', '0s', '0.0']) {
			''
		} else if def.type_name == 'string' {
			' (default "${initial}")'
		} else {
			' (default ${initial})'
		}
		fs.output('  -${label}\n    \t${usage}${suffix}\n')
	}
}

fn default_usage(fs &FlagSet) {
	fs.output('Usage of ${fs.name}:\n')
	fs.print_defaults()
}

// parse accepts -name and --name, stops at -- or the first positional argument,
// and invokes usage on errors and implicit help requests.
pub fn (mut fs FlagSet) parse(args []string) ! {
	fs.did_parse = true
	fs.remaining = args
	fs.parse_flags() or {
		help := err is HelpRequested
		if !help {
			fs.output('${err}\n')
		}
		fs.usage(fs)
		match fs.error_handling {
			.continue_on_error { return err }
			.exit_on_error { exit(if help { 0 } else { 2 }) }
			.panic_on_error { panic(err.msg()) }
		}
	}
}

fn (mut fs FlagSet) parse_flags() ! {
	for fs.remaining.len > 0 {
		arg := fs.remaining[0]
		if arg.len < 2 || arg[0] != `-` {
			return
		}
		fs.remaining = fs.remaining[1..]
		if arg == '--' {
			return
		}
		body := if arg[1] == `-` { arg[2..] } else { arg[1..] }
		name := body.all_before('=')
		if name == '' || name.starts_with('-') {
			return error('bad flag syntax: ${arg}')
		}
		def := fs.definitions[name] or {
			if name in ['h', 'help'] {
				return HelpRequested{}
			}
			return error('unknown flag: -${name}')
		}
		if name.len < body.len {
			fs.set(name, body[name.len + 1..])!
		} else if def.is_bool {
			fs.set(name, 'true')!
		} else if fs.remaining.len > 0 {
			text := fs.remaining[0]
			fs.remaining = fs.remaining[1..]
			fs.set(name, text)!
		} else {
			return error('flag needs an argument: -${name}')
		}
	}
}
