module main

import compute
import os

// Options carries one parsed vcompute command line.
struct Options {
	command string
mut:
	manifest       string
	out_dir        string
	slangc         string
	wgsl_validator string
	cache_dir      string
	no_cache       bool
}

fn main() {
	exit(run(os.args[1..]))
}

// run executes one command line and returns the process exit code.
fn run(args []string) int {
	opts := parse_args(args) or {
		eprintln('error: ${err.msg()}')
		return 1
	}
	match opts.command {
		'check' {
			count := check_manifest(opts.manifest) or {
				eprintln('error: ${err.msg()}')
				return 1
			}
			println('ok: ${count} program(s)')
		}
		'build' {
			summary := build_manifest(BuildOptions{
				manifest_path:  opts.manifest
				out_dir:        opts.out_dir
				slangc:         opts.slangc
				wgsl_validator: opts.wgsl_validator
				cache_dir:      opts.cache_dir
				use_cache:      !opts.no_cache
			}) or {
				eprintln('error: ${err.msg()}')
				return 1
			}
			println('built: ${summary.built} program(s), ${summary.cached} cached')
		}
		else {
			eprintln('error: unknown command ${opts.command}')
			return 1
		}
	}
	return 0
}

// check_manifest reads and validates a manifest, returning its program count.
// It also checks that every declared source exists next to the manifest.
fn check_manifest(path string) !int {
	manifest := compute.read_manifest(path)!
	dir := os.dir(os.abs_path(path))
	for program in manifest.programs {
		source := os.join_path(dir, program.source)
		if !os.exists(source) {
			return error('source of program ${program.name} does not exist: ${source}')
		}
	}
	return manifest.programs.len
}

// parse_args parses one vcompute command line without the program name.
fn parse_args(args []string) !Options {
	if args.len == 0 {
		return error('missing command; usage: vcompute check|build <manifest>')
	}
	command := args[0]
	if command !in ['check', 'build'] {
		return error('unknown command ${command}; expected check or build')
	}
	mut opts := Options{
		command: command
	}
	mut i := 1
	for i < args.len {
		arg := args[i]
		if arg in ['--out', '--slangc', '--wgsl-validator', '--cache'] {
			if i + 1 >= args.len {
				return error('flag ${arg} requires a value')
			}
			value := args[i + 1]
			if arg == '--out' {
				opts.out_dir = value
			} else if arg == '--slangc' {
				opts.slangc = value
			} else if arg == '--wgsl-validator' {
				opts.wgsl_validator = value
			} else {
				opts.cache_dir = value
			}
			i += 2
			continue
		}
		if arg == '--no-cache' {
			opts.no_cache = true
			i++
			continue
		}
		if arg.starts_with('-') {
			return error('unknown flag ${arg}')
		}
		if opts.manifest != '' {
			return error('unexpected argument ${arg}')
		}
		opts.manifest = arg
		i++
	}
	if opts.manifest == '' {
		return error('missing manifest path; usage: vcompute ${command} <manifest>')
	}
	return opts
}
