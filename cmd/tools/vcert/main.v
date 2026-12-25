// `v cert` generates, emits and verifies signed semantic build certificates.
module main

import crypto.ed25519
import encoding.hex
import json2
import os

@[params]
struct EmitOptions {
mut:
	output   string
	key      string
	artifact string
	memory   string = 'gc'
	target   string
	path     string
}

@[params]
struct VerifyOptions {
mut:
	pubkey      string
	require_sig bool
	artifact    string
}

const usage = 'usage:
  v cert keygen [-o keyfile]
  v cert emit -o <cert.json> [--key <keyfile|64-hex-seed>] [--artifact <path>]
              [--memory gc|none|freestanding] [--target <os-arch>] <path>
  v cert verify <cert.json> [--pubkey <keyfile|64-hex>] [--require-sig]
                [--artifact <path>]'

fn main() {
	code, lines := execute(os.args[1..])
	for line in lines {
		println(line)
	}
	exit(code)
}

// execute runs the CLI and returns the exit code together with its PASS/FAIL lines.
fn execute(args []string) (int, []string) {
	if args.len == 0 || args[0] in ['-h', '--help', 'help'] {
		return 0, usage.split('\n')
	}
	match args[0] {
		'keygen' {
			return run_keygen(args[1..])
		}
		'emit' {
			return run_emit(args[1..])
		}
		'verify' {
			return run_verify(args[1..])
		}
		else {
			return 2, ['FAIL: unknown cert subcommand `${args[0]}`', usage]
		}
	}
}

fn value_option(args []string, i int, name string) !(int, string) {
	prefix := name + '='
	if args[i].starts_with(prefix) {
		return i, args[i][prefix.len..]
	}
	if i + 1 >= args.len {
		return error('${name} requires a value')
	}
	return i + 1, args[i + 1]
}

fn run_keygen(args []string) (int, []string) {
	mut keyfile := 'vcert.key'
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg in ['-o', '--output', '-o=', '--output='] || arg.starts_with('-o=')
			|| arg.starts_with('--output=') {
			name := arg.all_before('=')
			i, keyfile = value_option(args, i, name) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg in ['-h', '--help'] {
			return 0, usage.split('\n')
		} else {
			return 2, ['FAIL: unexpected argument `${arg}`', usage]
		}
		i++
	}
	if keyfile == '' {
		return 2, ['FAIL: keygen requires a key file path', usage]
	}
	pubkey, privkey := ed25519.generate_key() or {
		return 1, ['FAIL: key generation: ${err.msg()}', 'FAIL: keygen']
	}
	key_dir := os.dir(keyfile)
	if key_dir != '' && !os.is_dir(key_dir) {
		os.mkdir_all(key_dir) or {
			return 1, [
				'FAIL: create key directory: ${err.msg()}',
				'FAIL: keygen',
			]
		}
	}
	os.write_file(keyfile, hex.encode(privkey.seed()) + '\n') or {
		return 1, ['FAIL: write key: ${err.msg()}', 'FAIL: keygen']
	}
	$if !windows {
		os.chmod(keyfile, 0o600) or {}
	}
	pubfile := keyfile + '.pub'
	os.write_file(pubfile, hex.encode(pubkey) + '\n') or {
		return 1, ['FAIL: write public key: ${err.msg()}', 'FAIL: keygen']
	}
	return 0, ['PASS: key ${keyfile}', 'PASS: pubkey ${pubfile}']
}

fn run_emit(args []string) (int, []string) {
	mut opts := EmitOptions{}
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg.starts_with('-o') || arg.starts_with('--output') {
			i, opts.output = value_option(args, i, arg.all_before('=')) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg.starts_with('--key') {
			i, opts.key = value_option(args, i, arg.all_before('=')) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg.starts_with('--artifact') {
			i, opts.artifact = value_option(args, i, arg.all_before('=')) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg.starts_with('--memory') {
			i, opts.memory = value_option(args, i, arg.all_before('=')) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg.starts_with('--target') {
			i, opts.target = value_option(args, i, arg.all_before('=')) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg in ['-h', '--help'] {
			return 0, usage.split('\n')
		} else if arg.starts_with('-') && arg != '-' {
			return 2, ['FAIL: unknown option `${arg}`', usage]
		} else {
			if opts.path != '' {
				return 2, ['FAIL: multiple source paths given', usage]
			}
			opts.path = arg
		}
		i++
	}
	if opts.output == '' || opts.path == '' {
		return 2, ['FAIL: emit requires -o <cert.json> and <path>', usage]
	}
	if opts.memory !in valid_memory_models {
		return 2, ['FAIL: invalid memory model `${opts.memory}`', usage]
	}
	cert := build_certificate(opts.path, opts) or {
		return 1, ['FAIL: emit: ${err.msg()}', 'FAIL: emit ${opts.output}']
	}
	out_dir := os.dir(opts.output)
	if out_dir != '' && !os.is_dir(out_dir) {
		os.mkdir_all(out_dir) or {
			return 1, [
				'FAIL: create output directory: ${err.msg()}',
				'FAIL: emit',
			]
		}
	}
	text := json2.encode(cert, prettify: true)
	os.write_file(opts.output, text + '\n') or {
		return 1, ['FAIL: write certificate: ${err.msg()}', 'FAIL: emit ${opts.output}']
	}
	return 0, [
		'PASS: emit ${opts.output} (${cert.sources.len} sources, merkle ${cert.merkle_root[..16]})',
	]
}

fn run_verify(args []string) (int, []string) {
	mut opts := VerifyOptions{}
	mut cert_path := ''
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg.starts_with('--pubkey') {
			i, opts.pubkey = value_option(args, i, arg.all_before('=')) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg.starts_with('--artifact') {
			i, opts.artifact = value_option(args, i, arg.all_before('=')) or {
				return 2, ['FAIL: ${err.msg()}', usage]
			}
		} else if arg == '--require-sig' {
			opts.require_sig = true
		} else if arg in ['-h', '--help'] {
			return 0, usage.split('\n')
		} else if arg.starts_with('-') && arg != '-' {
			return 2, ['FAIL: unknown option `${arg}`', usage]
		} else {
			if cert_path != '' {
				return 2, ['FAIL: multiple certificate paths given', usage]
			}
			cert_path = arg
		}
		i++
	}
	if cert_path == '' {
		return 2, ['FAIL: verify requires <cert.json>', usage]
	}
	return verify_certificate(cert_path, opts)
}
