// A reference external backend for `v -b ext:<command>`.
//
// The compiler still generates C (the C backend is the IR) and runs:
//   ext_c_backend --c <file.c> --cc <compiler> --os <os> --arch <arch> --emit <exe|object> --out <path>
// This program parses those arguments and asks the given C compiler to build
// `--out` from `--c`. Build it first, then pass its executable path:
//   v -o ext_c_backend examples/backend/ext_c_backend.v
//   v -b ext:./ext_c_backend -cc gcc examples/hello_world.v
module main

import os

struct Options {
mut:
	c_file    string
	cc        string = 'cc'
	target_os string
	arch      string
	emit      string = 'exe'
	out       string
}

fn parse_options(args []string) !Options {
	mut options := Options{}
	mut i := 0
	for i < args.len {
		flag := args[i]
		if flag !in ['--c', '--cc', '--os', '--arch', '--emit', '--out'] {
			return error('unknown option `${flag}`')
		}
		if i + 1 >= args.len {
			return error('missing value for `${flag}`')
		}
		value := args[i + 1]
		match flag {
			'--c' { options.c_file = value }
			'--cc' { options.cc = value }
			'--os' { options.target_os = value }
			'--arch' { options.arch = value }
			'--emit' { options.emit = value }
			'--out' { options.out = value }
			else { return error('unknown option `${flag}`') }
		}
		i += 2
	}
	if options.c_file == '' {
		return error('missing --c <file.c>')
	}
	if options.out == '' {
		return error('missing --out <path>')
	}
	if options.emit !in ['exe', 'object'] {
		return error('unsupported --emit `${options.emit}`; expected exe or object')
	}
	return options
}

fn main() {
	options := parse_options(os.args[1..]) or {
		eprintln('ext_c_backend: ${err.msg()}')
		eprintln('usage: ext_c_backend --c <file.c> [--cc <compiler>] [--os <os>] [--arch <arch>] --emit <exe|object> --out <path>')
		exit(2)
	}
	// The driver already selected the C compiler for --os/--arch. What it
	// cannot pass through --cc are the per-target driver flags, so this
	// reference backend adds the one a MinGW GCC needs to accept V's
	// `wmain` entry point.
	mut command := [options.cc]
	if options.emit == 'object' {
		command << ['-c', options.c_file, '-o', options.out]
	} else {
		if options.target_os == 'windows' {
			command << '-municode'
		}
		command << [options.c_file, '-o', options.out]
	}
	code := os.system_args(command)
	if code != 0 {
		eprintln('ext_c_backend: `${command[0]}` exited with code ${code}')
		exit(if code < 0 { 1 } else { code })
	}
}
