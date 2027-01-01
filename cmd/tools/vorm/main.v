module main

import os
import time
import db.sqlite
import orm.schema as orm_schema

// The tool links only the bundled SQLite driver: building it must not require
// libpq or libmysqlclient on machines that never use PostgreSQL or MySQL.
// Their drivers expose `schema_snapshot()` too, so an application can dump
// those schemas in a few lines and check the file with `-orm-schema`.
const usage = 'Usage: v orm <command> [options]

Commands:
  dump     Read a SQLite database schema and print or write a snapshot.
  check    Dump a SQLite database schema, then run the compiler with -orm-schema.
           With -orm-schema, check against an existing snapshot of any dialect.
  migrate  Create migration files or run the project db/migrate.vsh hook.

dump:
  v orm dump --sqlite <file> [-o <snapshot>]

check:
  v orm check --sqlite <file> [v options] [files]
  v orm check -orm-schema <snapshot> [v options] [files]

migrate:
  v orm migrate create <name>
  v orm migrate up|down|status [args...]'

fn main() {
	// When launched via `v orm`, os.args[1] is the subcommand name 'orm'.
	raw := os.args[1..]
	args := if raw.len > 0 && raw[0] == 'orm' { raw[1..] } else { raw }
	if args.len == 0 || args[0] in ['-h', '--help', 'help'] {
		println(usage)
		return
	}
	match args[0] {
		'dump' { dump_command(args[1..]) }
		'check' { check_command(args[1..]) }
		'migrate' { migrate_command(args[1..]) }
		else {
			eprintln('unknown `orm` command `${args[0]}`')
			eprintln(usage)
			exit(2)
		}
	}
}

fn dump_command(args []string) {
	connection_args, output := split_output(args)
	snapshot := dump_schema(connection_args) or {
		eprintln('v orm dump: ${err.msg()}')
		exit(1)
	}
	text := snapshot.encode()
	if output != '' {
		os.write_file(output, text) or {
			eprintln('v orm dump: cannot write `${output}`: ${err.msg()}')
			exit(1)
		}
		return
	}
	print(text)
}

fn check_command(args []string) {
	if args.len == 0 {
		eprintln('v orm check: expected a connection option or -orm-schema')
		eprintln(usage)
		exit(2)
	}
	mut schema_path := ''
	mut compiler_args := []string{}
	mut temporary := false
	if args[0] == '-orm-schema' {
		if args.len < 2 {
			eprintln('v orm check: -orm-schema needs a file')
			exit(2)
		}
		schema_path = args[1]
		compiler_args = args[2..].clone()
	} else if args[0] == '--sqlite' {
		if args.len < 2 {
			eprintln('v orm check: --sqlite needs a database file')
			exit(2)
		}
		snapshot := dump_schema(args[..2]) or {
			eprintln('v orm check: ${err.msg()}')
			exit(1)
		}
		schema_path = os.join_path(os.vtmp_dir(),
			'vorm_check_${os.getpid()}_${time.now().unix_nano()}.txt')
		temporary = true
		os.write_file(schema_path, snapshot.encode()) or {
			eprintln('v orm check: cannot write `${schema_path}`: ${err.msg()}')
			exit(1)
		}
		compiler_args = args[2..].clone()
	} else {
		eprintln('v orm check: expected --sqlite or -orm-schema')
		eprintln(usage)
		exit(2)
	}
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	mut command := [vexe, '-orm-schema', schema_path]
	command << compiler_args
	result := os.exec(command)
	if temporary {
		os.rm(schema_path) or {}
	}
	print(result.output)
	exit(result.exit_code)
}

// dump_schema connects to the database named by args and reads its schema.
fn dump_schema(args []string) !orm_schema.Schema {
	if args.len == 0 {
		return error('expected --sqlite')
	}
	if args[0] == '--sqlite' {
		if args.len < 2 {
			return error('--sqlite needs a database file')
		}
		if !os.is_file(args[1]) {
			return error('SQLite database `${args[1]}` does not exist or is not a file')
		}
		mut db := sqlite.connect_full(args[1], [.readonly], '')!
		defer {
			db.close() or {}
		}
		return db.schema_snapshot()!
	}
	return error('unknown connection option `${args[0]}`')
}

// split_output removes `-o <file>` / `--output <file>` from args.
fn split_output(args []string) ([]string, string) {
	mut rest := []string{}
	mut output := ''
	mut i := 0
	for i < args.len {
		if args[i] in ['-o', '--output'] && i + 1 < args.len {
			output = args[i + 1]
			i += 2
			continue
		}
		rest << args[i]
		i++
	}
	return rest, output
}
