// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license that can be found in the LICENSE file.
module main

import os
import flag { Command, CommandOption }
import v.token
import v.vmod

// Note: this program follows a similar convention as Rust cargo:
// `init` creates the structure of project in the current directory,
// `new` creates the structure of a project in a sub directory.

struct Create {
mut:
	name        string
	description string
	version     string
	license     string
	files       []ProjectFiles
	new_dir     bool
	template    Template
}

struct ProjectFiles {
	path    string
	content string
}

enum Template {
	bin
	lib
	web
}

fn main() {
	flags := [
		CommandOption{
			flag:        .bool
			name:        'bin'
			description: 'Use the template for an executable application [default].'
		},
		CommandOption{
			flag:        .bool
			name:        'lib'
			description: 'Use the template for a library project.'
		},
		CommandOption{
			flag:        .bool
			name:        'web'
			description: 'Use the template for a veb project.'
		},
		CommandOption{
			flag:        .bool
			name:        'agents-md'
			description: 'Generate an `AGENTS.md` contributor contract for AI agents.'
		},
	]
	mut cmd := Command{
		flags:      [
			CommandOption{
				flag:        .bool
				name:        'help'
				description: 'Print help information.'
				global:      true
			},
		]
		posix_mode: true
		commands:   [
			Command{
				name:        'new'
				usage:       '<project_name>'
				description: [
					'Creates a new V project in a directory with the specified project name.',
					'',
					'When run in a terminal, a setup prompt is started to create a `v.mod` file with',
					'the projects metadata; the <project_name> argument can then be omitted and',
					'entered in the prompts dialog. When stdin is not a terminal (piped/redirected,',
					'e.g. in CI) the prompts are skipped, defaults are used, and <project_name> is',
					'required.',
					'Library names must start with a lowercase letter, use lowercase letters, digits',
					'or underscores, and cannot be V keywords.',
					'If Git is installed, `git init` will be performed during the setup.',
					'Pass `--agents-md` to also generate an `AGENTS.md` contributor contract.',
				].join_lines()
				parent:      &Command{
					name: 'v'
				}
				posix_mode:  true
				flags:       flags
				pre_execute: validate
				execute:     new_project
			},
			Command{
				name:        'init'
				description: [
					'Sets up a V project within the current directory.',
					'',
					"If no `v.mod` exists, a setup prompt is started to create one with the project's metadata.",
					'If a valid `v.mod` exists, its module name is used and the manifest is preserved.',
					'The prompts run only when stdin is a terminal; otherwise the defaults are used.',
					'If no `.v` file exists, a project template is generated.',
					'If Git is installed and this directory is outside a Git worktree, setup runs `git init`.',
					'Pass `--agents-md` to also generate an `AGENTS.md` contributor contract.',
				].join_lines()
				parent:      &Command{
					name: 'v'
				}
				posix_mode:  true
				flags:       flags
				pre_execute: validate
				execute:     init_project
			},
		]
	}
	cmd.parse(os.args)
}

fn validate(cmd Command) ! {
	if cmd.flags.get_bool('help')! {
		cmd.execute_help()
		exit(0)
	}
	if cmd.args.len > 1 {
		cerror('too many arguments.\n')
		cmd.execute_help()
		exit(2)
	}
}

fn new_project(cmd Command) ! {
	mut c := Create{
		template: get_template(cmd)
		new_dir:  true
	}
	c.prompt(cmd.args)
	println('Initialising ...')
	// Generate project files based on `Create.files`.
	c.create_files_and_directories()
	c.write_vmod()
	c.write_gitattributes()
	c.write_editorconfig()
	if cmd.flags.get_bool('agents-md') or { false } {
		c.write_agents_md()
	}
	c.create_git_repo(c.name)
}

fn init_project(cmd Command) ! {
	mut c := Create{
		template: get_template(cmd)
	}
	dir_name := check_name(os.file_name(os.getwd()))
	has_manifest := os.exists('v.mod')
	if has_manifest {
		if mod := vmod.from_file('v.mod') {
			c.name = mod.name
		}
	}
	if c.name == '' {
		c.name = dir_name.replace('-', '_')
		if c.template == .lib && !valid_library_name(c.name) {
			cerror('invalid library module name `${c.name}`')
			exit(1)
		}
	}
	if !has_manifest {
		c.prompt(cmd.args)
		c.write_vmod()
		if dir_name.contains('-') {
			println('The directory name `${dir_name}` is invalid as a module name. The module name in `v.mod` was set to `${c.name}`')
		}
	}
	println('Initialising ...')
	c.create_files_and_directories()
	c.write_gitattributes()
	c.write_editorconfig()
	if cmd.flags.get_bool('agents-md') or { false } {
		c.write_agents_md()
	}
	c.create_git_repo('.')
}

// prompt_input asks for a line of input, but only when stdin is a terminal.
// When it is not (piped input, CI, some IDE terminals), the interactive prompt
// would block forever waiting for input that never arrives, making
// `v new`/`v init` appear to hang, so return `default` instead. See #28061.
fn prompt_input(prompt string, default string) string {
	if os.is_atty(0) == 0 {
		return default
	}
	return os.input(prompt)
}

fn (mut c Create) prompt(args []string) {
	if c.name == '' {
		c.name = check_name(args[0] or { prompt_input('Input your project name: ', '') })
		if c.name == '' {
			eprintln('')
			cerror('project name cannot be empty; pass it on the command line, e.g. `v new my_project`')
			exit(1)
		}
		if c.name.contains('-') {
			eprintln('')
			cerror('`${c.name}` should not contain hyphens')
			exit(1)
		}
		if c.template == .lib && !valid_library_name(c.name) {
			cerror('invalid library module name `${c.name}`')
			exit(1)
		}
		if os.is_dir(c.name) {
			eprintln('')
			cerror('`${c.name}` folder already exists')
			exit(3)
		}
	}
	c.description = prompt_input('Input your project description: ', '')
	default_version := '0.0.0'
	c.version = prompt_input('Input your project version: (${default_version}) ', default_version)
	if c.version == '' {
		c.version = default_version
	}
	default_license := 'MIT'
	c.license = prompt_input('Input your project license: (${default_license}) ', default_license)
	if c.license == '' {
		c.license = default_license
	}
}

fn get_template(cmd Command) Template {
	bin := cmd.flags.get_bool('bin') or { false }
	lib := cmd.flags.get_bool('lib') or { false }
	web := cmd.flags.get_bool('web') or { false }
	if (bin && lib) || (bin && web) || (lib && web) {
		eprintln("error: can't use more then one template")
		exit(2)
	}
	return match true {
		lib { .lib }
		web { .web }
		else { .bin }
	}
}

fn cerror(e string) {
	eprintln('error: ${e}.')
}

fn valid_library_name(name string) bool {
	if name == '' || name[0] < `a` || name[0] > `z` || token.Token.from_string_tinyv(name).is_keyword() {
		return false
	}
	for ch in name {
		if (ch < `a` || ch > `z`) && !ch.is_digit() && ch != `_` {
			return false
		}
	}
	return true
}

fn check_name(name string) string {
	if name.trim_space().len == 0 {
		eprintln('')
		cerror('project name cannot be empty')
		exit(1)
	}
	if name.is_title() {
		mut cname := name.to_lower()
		if cname.contains(' ') {
			cname = cname.replace(' ', '_')
		}
		eprintln('warning: the project name cannot be capitalized, the name will be changed to `${cname}`')
		return cname
	}
	if name.contains(' ') {
		cname := name.replace(' ', '_')
		eprintln('warning: the project name cannot contain spaces, the name will be changed to `${cname}`')
		return cname
	}
	return name
}

fn (c &Create) write_vmod() {
	path := if c.new_dir { '${c.name}/v.mod' } else { 'v.mod' }
	content := vmod.encode(vmod.Manifest{
		name:        c.name
		description: c.description
		version:     c.version
		license:     c.license
	}) + '\n'
	os.write_file(path, content) or { panic(err) }
}

fn (c &Create) write_gitattributes() {
	path := if c.new_dir { '${c.name}/.gitattributes' } else { '.gitattributes' }
	if !c.new_dir && os.exists(path) {
		return
	}
	content := '* text=auto eol=lf
*.bat eol=crlf

*.v linguist-language=V
*.vv linguist-language=V
*.vsh linguist-language=V
v.mod linguist-language=V
.vdocignore linguist-language=ignore
'
	os.write_file(path, content) or { panic(err) }
}

fn (c &Create) write_editorconfig() {
	path := if c.new_dir { '${c.name}/.editorconfig' } else { '.editorconfig' }
	if !c.new_dir && os.exists(path) {
		return
	}
	content := '[*]
charset = utf-8
end_of_line = lf
insert_final_newline = true
trim_trailing_whitespace = true

[*.v]
indent_style = tab
'
	os.write_file(path, content) or { panic(err) }
}

fn (c &Create) write_agents_md() {
	path := if c.new_dir { '${c.name}/AGENTS.md' } else { 'AGENTS.md' }
	if !c.new_dir && (os.exists(path) || os.is_link(path)) {
		return
	}
	// Fall back to the directory name when no project name is available.
	name := if c.name == '' { os.file_name(os.getwd()) } else { c.name }
	kind := match c.template {
		.bin { 'binary (application)' }
		.lib { 'library' }
		.web { 'web' }
	}
	entry := match c.template {
		.bin, .web {
			if c.new_dir || os.is_file('main.v') {
				'- `main.v` holds `fn main`'
			} else {
				'- Application V sources hold `fn main`.'
			}
		}
		.lib {
			filename := library_filename(name.replace('-', '_'))
			if c.new_dir || os.is_file(filename) {
				'- `${filename}` is the module root (public API)'
			} else {
				'- Library V sources define the public API.'
			}
		}
	}
	mut lines := ['# AGENTS.md - ${name}',
		'> Generated by `v new`/`v init`. Short contract for AI/human contributors.', '', '## Commands']
	if c.template != .lib {
		lines << '- Run: `v run .`'
	}
	lines << ['- Test: `v test .`', '- Format: `v fmt -w .`', '- Vet: `v vet .`', '', '## Layout',
		entry, '- Add `*_test.v` files alongside sources or in `tests/`.', '', '## Conventions',
		'- Tabs for indentation (see `.editorconfig`)', '- Run `v fmt -w .` before every commit',
		'- Run `v test .` before pushing', '', '## V skills (bundled agent skills)',
		'- Catalog: `v skills list`', '- Install only what this project needs:',
		'  `v skills add <name>` (project) or `v skills add <name> --global`',
		'- Refresh changed bundles: `v skills update` (add `--global` for a global install)',
		'- Remove: `v skills remove <name>`',
		'- Installed under `.agents/skills/<name>/` (project) or `~/.agents/skills/<name>/` (global)',
		'- Common skills: `v-lang`, `v-workflow`, `v-testing`,',
		'  `v-tools`, `v-mcp` (full list: `v skills list`).', '', '## V MCP server',
		'- Start: `v mcp serve` (stdio) or `v mcp serve --http <addr>`',
		'- Compact (check + stdlib docs only): `v mcp serve --compact`',
		'- Read-only sessions: `v mcp serve --read-only`',
		'- Useful tools: `v_project_info`, `v_check`, `v_symbols`,',
		'  `v_stdlib_doc`, `v_format`, `v_test_run`, `v_affected`, `v_verify`',
		'- Resources: `v://version`, `v://help/*`, `v://docs/language`;',
		'  expose workspace files with `--docs SPEC`',
		'- Prefer MCP tools over guessing signatures or editing blind.', '', '## Notes',
		'- Project type: ${kind}', '- Contains: commands, layout, conventions, skills/MCP pointers,',
		'  project type and description.',
		'- Does not contain: secrets, absolute paths, generated binaries,',
		'  local machine state, or vendored docs (use `v skills`/MCP).',
		'- V MCP and skills are optional; all commands above work without them.']
	if c.description != '' {
		lines << '- Description: ${c.description}'
	}
	lines << ''
	os.write_file(path, lines.join_lines()) or { panic(err) }
}

fn (c &Create) create_git_repo(dir string) {
	if git := os.find_abs_path_of_executable('git') {
		in_worktree := !c.new_dir && os.exec([git, '-C', dir, 'rev-parse', '--show-toplevel']).exit_code == 0
		if !in_worktree && !os.exists(os.join_path(dir, '.git')) {
			res := os.exec([git, 'init', dir])
			if res.exit_code != 0 {
				eprintln('')
				cerror('unable to initialize a git repository')
				exit(4)
			}
		}
	}
	ignore_path := '${dir}/.gitignore'
	if os.exists(ignore_path) {
		return
	}
	mut ignore_content := '# Binaries for programs and plugins
main
${c.name}
*.exe
*.exe~
*.so
*.dylib
*.dll

# Ignore binary output folders
bin/

# Ignore common editor/system specific metadata
.DS_Store
.idea/
.vscode/
*.iml

# ENV
.env

# Web assets and local databases
*.db
*.js

# Modules installed with `v install --local` land beside this file, one
# directory per module. Add them here if they should stay out of the repo.
'
	if c.template == .lib {
		// Binary patterns can also match the library or its tests directory.
		ignore_content += '\n# Library sources\n!/${c.name.replace('-', '_')}/\n!/tests/\n'
	}
	os.write_file(ignore_path, ignore_content) or {}
}

fn (mut c Create) create_files_and_directories() {
	// Set project template files for `v new` or when no `.v` files exists during `v init`.
	if c.new_dir || os.walk_ext('.', '.v').len == 0 {
		match c.template {
			.bin { c.set_bin_project_files() }
			.lib { c.set_lib_project_files() }
			.web { c.set_web_project_files() }
		}
	}
	for file in c.files {
		if !c.new_dir && (os.exists(file.path) || os.is_link(file.path)) {
			continue
		}
		os.mkdir_all(os.dir(file.path)) or { panic(err) }
		os.write_file(file.path, file.content) or { panic(err) }
	}
	kind := match c.template {
		.bin { 'binary (application)' }
		.lib { 'library' }
		.web { 'web' }
	}

	println('Created ${kind} project `${c.name}`')
}
