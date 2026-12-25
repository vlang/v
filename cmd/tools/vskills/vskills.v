// `v skills` installs the agent skills that ship with the V compiler.
//
// A skill is a directory with a `SKILL.md` entry point, the layout coding agents
// already read: opencode, Claude Code and others look for skills under
// `.agents/skills`. A project install lands in the repository and is shared with
// the team; a `--global` install lands in the user's home directory and applies
// to every project on the machine.
//
// Usage:
//   v skills list                    list the bundled catalog and what is installed
//   v skills list --from ...         list the skills an MCP server advertises
//   v skills add <name>              install one bundled skill into this project
//   v skills add <name> --from ...   install a skill an MCP server advertises
//   v skills add <name> --global     install it for the current user
//   v skills remove <name>           uninstall it from this project
//   v skills update [<name>...]      refresh installed skills whose bundle changed
//   v skills path <name>             print where a skill is installed
module main

import crypto.sha256
import encoding.base64
import json2 as json
import mcp
import mcp.vfs
import os
import rand
import v.skills

const usage = 'Usage: v skills list [--global]\n' +
	'       v skills list --from (--http URL | --stdio -- CMD ARGS...)\n' +
	'       v skills add <name> [--global] [--force] [--dry-run]\n' +
	'       v skills add <name> --from (--http URL | --stdio -- CMD ARGS...)\n' +
	'       v skills remove <name> [--global] [--dry-run]\n' +
	'       v skills update [<name>...] [--global] [--force] [--dry-run]\n' +
	'       v skills path <name> [--global]\n' +
	'\n' +
	'Options:\n' +
	'  --global      use ~/.agents/skills instead of the project directory\n' +
	'  --force       overwrite an already installed skill of the same name\n' +
	'  --dry-run     report what would happen without writing anything\n' +
	'  --from        read the skills an MCP server advertises: list and add only\n' +
	'  --http <url>  with --from: read a Streamable HTTP endpoint\n' +
	'  --stdio --    with --from: run a stdio server; everything after -- is its command\n' +
	'  --name <name> with --from: name the server in messages\n' +
	'  --bearer-token-env <var>  with --from: read an HTTP bearer token from <var>\n' +
	'  -h, --help    show this help and exit\n' +
	'\n' +
	'Skills are installed into .agents/skills/<name>/, which the coding agents\n' +
	'read from a project, or ~/.agents/skills/<name>/ with --global.\n' +
	'\n' +
	'`update` refreshes the skills whose bundled copy has changed since they\n' +
	'were installed. It does not touch a skill whose files were edited here:\n' +
	'those are reported and need --force.\n'

// Output is what one run reported.
//
// The subcommands build their answer instead of printing it, so the command line
// can be tested in process and so a caller embedding this logic gets the text
// rather than a side effect.
struct Output {
pub mut:
	// lines go to standard output.
	lines []string
	// errors go to standard error.
	errors []string
	// code is the process exit code.
	code int
}

// text is everything the run said, which is what a test asserts on.
pub fn (o Output) text() string {
	mut all := o.lines.clone()
	all << o.errors
	return all.join('\n')
}

// fn main runs the command line and prints what the subcommand reported.
fn main() {
	// A leading `--` is dropped, as before, but later ones are kept: after
	// `--stdio`, `--` is the delimiter before the server command. A stray `--`
	// elsewhere is ignored by the option parser, which is what the old
	// blanket filter did.
	raw := os.args[1..]
	passed := if raw.len > 0 && raw[0] == '--' { raw[1..] } else { raw }
	args := if passed.len > 0 && passed[0] == 'skills' { passed[1..] } else { passed }
	if args.len == 0 || args[0] in ['-h', '--help', 'help'] {
		print(usage)
		exit(if args.len == 0 { 1 } else { 0 })
	}
	vroot := find_vroot(os.getenv_opt('VEXE') or { os.executable() }) or {
		find_vroot(@VEXE) or {
			eprintln('v skills: could not find the V source tree from `${os.executable()}`')
			exit(1)
		}
	}
	out := run_at(vroot, os.getwd(), args)
	for line in out.lines {
		println(line)
	}
	for line in out.errors {
		eprintln(line)
	}
	if out.code != 0 && out.errors.len == 0 {
		eprint(usage)
	}
	exit(out.code)
}

// run_at runs one subcommand against the bundled skills in `vroot`, with `base` as
// the project root.
fn run_at(vroot string, base string, args []string) Output {
	mut argv := args.clone()
	for argv.len > 0 && argv[0] == '--' {
		argv = argv[1..]
	}
	if argv.len == 0 {
		return Output{
			errors: ['v skills: name a subcommand']
			code:   1
		}
	}
	// The flags are read from the whole command line, so `--help` works without a
	// subcommand in front of it.
	if argv[0] in ['-h', '--help', 'help'] {
		return Output{
			lines: usage.split_into_lines()
		}
	}
	opts := parse_options(argv[1..], base)
	if opts.help {
		return Output{
			lines: usage.split_into_lines()
		}
	}
	if opts.problem != '' {
		return Output{
			errors: ['v skills: ${opts.problem}']
			code:   1
		}
	}
	if opts.bad_flag != '' {
		return Output{
			errors: ['v skills: unknown option `${opts.bad_flag}`']
			code:   1
		}
	}
	if opts.from {
		if opts.server.uri == '' && opts.server.command.len == 0 {
			return Output{
				errors: ['v skills: --from needs a server: --http URL or --stdio -- CMD ARGS...']
				code:   1
			}
		}
		if argv[0] !in ['list', 'add'] {
			return Output{
				errors: ['v skills: --from is only supported by list and add']
				code:   1
			}
		}
	}
	match argv[0] {
		'list' {
			return list(vroot, opts)
		}
		'add' {
			return add(vroot, opts)
		}
		'remove' {
			return remove(opts)
		}
		'update' {
			return update(vroot, opts)
		}
		'path' {
			return path_of(vroot, opts)
		}
		else {
			return Output{
				errors: ['v skills: unknown subcommand `${args[0]}`']
				code:   1
			}
		}
	}
}

// Options are the flags shared by the subcommands.
struct Options {
pub mut:
	// scope is where the skill is installed.
	scope skills.Scope
	// base is the project root, used for a project install.
	base string
	// force overwrites an installed skill.
	force bool
	// dry_run reports without writing.
	dry_run bool
	// from selects a remote MCP server instead of the bundled catalog.
	from bool
	// server is the remote server `--from` reads.
	server vfs.ServerSpec
	// names are the skill names the user named.
	names []string
	// help is set when the user asked for the usage text.
	help bool
	// bad_flag holds an unrecognised option, which is an error rather than a
	// silently ignored argument: a typo in `--dry-run` must not become a real
	// install.
	bad_flag string
	// problem holds a recognised option that is missing its value.
	problem string
}

// parse_options reads the flags and the skill names out of `args`.
//
// `--from` switches to a remote server and is followed by the same selection
// flags `v mcp mount` reads: `--http URL`, or `--stdio -- CMD ARGS...` where
// everything after `--` belongs to the server.
fn parse_options(args []string, base string) Options {
	mut opts := Options{
		scope: .project_root
		base:  base
	}
	// The server selection is collected here and assigned once: ServerSpec's
	// fields are immutable.
	mut uri := ''
	mut server_name := ''
	mut bearer := ''
	mut command := []string{}
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg == '--from' {
			opts.from = true
			i++
			continue
		}
		if opts.from {
			match arg {
				'--http' {
					if i + 1 >= args.len {
						opts.problem = '--http needs a URL'
						return opts
					}
					uri = args[i + 1]
					i += 2
					continue
				}
				'--name' {
					if i + 1 >= args.len {
						opts.problem = '--name needs a value'
						return opts
					}
					server_name = args[i + 1]
					i += 2
					continue
				}
				'--bearer-token-env' {
					if i + 1 >= args.len {
						opts.problem = '--bearer-token-env needs a variable name'
						return opts
					}
					bearer = args[i + 1]
					i += 2
					continue
				}
				'--stdio' {
					if i + 2 >= args.len || args[i + 1] != '--' {
						opts.problem = '--stdio takes the server command after --'
						return opts
					}
					uri = 'stdio://'
					command = args[i + 2..].clone()
					i = args.len
					continue
				}
				else {}
			}
		}
		match arg {
			'--global' {
				opts.scope = .home_dir
			}
			'--force' {
				opts.force = true
			}
			'--dry-run' {
				opts.dry_run = true
			}
			'-h', '--help' {
				opts.help = true
			}
			'--' {
				// A separator that is not part of a stdio target is ignored, so
				// `v skills add -- alpha` keeps working as it did.
			}
			else {
				if arg.starts_with('-') {
					if opts.bad_flag == '' {
						opts.bad_flag = arg
					}
					i++
					continue
				}
				opts.names << arg
			}
		}
		i++
	}
	opts.server = vfs.ServerSpec{
		uri:              uri
		name:             server_name
		bearer_token_env: bearer
		command:          command
	}
	return opts
}

// list prints the bundled catalog and where each skill stands in both scopes.
fn list(vroot string, opts Options) Output {
	if opts.from {
		return list_remote(opts)
	}
	project_dir := skills.target_dir(.project_root, opts.base)
	global_dir := skills.target_dir(.home_dir, '')
	catalog := skills.catalog(vroot)
	if catalog.len == 0 {
		return Output{
			errors: ['v skills: no bundled skills found under `${skills.bundled_root(vroot)}`']
			code:   1
		}
	}
	in_project := skills.installed(project_dir)
	in_global := skills.installed(global_dir)
	// `refresh_candidates` is the split `update` acts on, so `list` reports the
	// same three cases `update` will. A single "out of date" word would say a
	// local edit was pending work, and following that advice would delete it.
	project_refreshable, project_held := skills.refresh_candidates(vroot, project_dir)
	global_refreshable, global_held := skills.refresh_candidates(vroot, global_dir)
	mut out := Output{
		lines: ['bundled in ${skills.bundled_root(vroot)}', '']
	}
	for skill in catalog {
		out.lines << skill.name
		out.lines << '	${skill.description}'
		for relative in skill.files {
			out.lines << '	${relative}'
		}
		out.lines << '\tstatus: ${marker(skill.name, in_project, project_refreshable, project_held, in_global, global_refreshable, global_held)}'
	}
	out.lines << ''
	out.lines << 'project: ${project_dir}${exists_mark(project_dir)}'
	out.lines << 'global:  ${global_dir}${exists_mark(global_dir)}'
	// `catalog` skips what it cannot read, so a bundle whose front matter is broken
	// would otherwise be invisible here. Report it instead: it cannot be installed,
	// and the reason belongs next to the catalog it belongs to.
	for problem in skills.invalid_bundled(vroot) {
		out.errors << 'v skills: cannot install ${problem}'
	}
	if out.errors.len > 0 {
		out.code = 1
	}
	return out
}

// marker says where a skill is installed, so `list` shows one line per skill that
// says what is true rather than making the reader check the paths.
//
// An installed skill that is not plain `installed` says which of the two
// remaining cases it is, because the two need different actions: a stale copy is
// refreshed by `v skills update`, while an edited or unrecorded one is held back
// unless `--force` is passed. Naming them is the point; a single "out of date"
// covers both and would invite a refresh that discards a local edit.
fn marker(name string, in_project []string, project_refreshable []string,
	project_held []string, in_global []string, global_refreshable []string,
	global_held []string) string {
	mut marks := []string{}
	for part in [
		scoped_mark('project', name, in_project, project_refreshable, project_held),
		scoped_mark('global', name, in_global, global_refreshable, global_held),
	] {
		if part != '' {
			marks << part
		}
	}
	if marks.len == 0 {
		return 'not installed'
	}
	return marks.join(', ')
}

// scoped_mark is one scope's half of a status line, or '' when the skill is not
// installed there.
fn scoped_mark(scope string, name string, installed []string, refreshable []string,
	held []string) string {
	if name !in installed {
		return ''
	}
	command := if scope == 'global' { 'v skills update --global' } else { 'v skills update' }
	if name in refreshable {
		return '${scope} (stale: ${command} refreshes it)'
	}
	if name in held {
		return '${scope} (edited or unrecorded: ${command} needs --force)'
	}
	return scope
}

// exists_mark annotates a directory that is not there yet.
fn exists_mark(dir string) string {
	return if os.is_dir(dir) { '' } else { ' (missing)' }
}

// add installs one or more bundled skills.
fn add(vroot string, opts Options) Output {
	if opts.names.len == 0 {
		return Output{
			errors: ['v skills: name a skill to add; run `v skills list` to see them']
			code:   1
		}
	}
	if opts.from {
		return add_remote(opts)
	}
	dir := target(opts)
	mut out := Output{}
	mut failed := false
	for name in opts.names {
		skill := skills.find(vroot, name) or {
			out.errors << 'v skills: no bundled skill called `${name}`; run `v skills list`'
			failed = true
			continue
		}
		// Reported here rather than left to `install`, so the message names the rule
		// that was broken instead of only saying the install failed.
		skills.validate_bundle(skill.directory) or {
			out.errors << 'v skills: `${name}` cannot be installed: ${err.msg()}'
			failed = true
			continue
		}
		result := skills.install(skill, dir, skills.InstallOptions{
			force:   opts.force
			dry_run: opts.dry_run
		}) or {
			out.errors << 'v skills: could not install `${name}`: ${err.msg()}'
			failed = true
			continue
		}
		out.lines << report_add(result, opts.force)
	}
	if failed {
		out.code = 1
	}
	return out
}

// report_add renders what one install did, saying plainly when nothing was written
// so a skipped skill is not mistaken for an installed one.
fn report_add(result skills.InstallResult, force bool) string {
	if result.dry_run {
		return '${result.skill}: would write ${result.written.len} file(s) to ${result.path}'
	}
	if result.skipped {
		return '${result.skill}: already installed at ${result.path}; pass --force to overwrite'
	}
	verb := if force { 'reinstalled' } else { 'installed' }
	return '${result.skill}: ${verb} ${result.written.len} file(s) at ${result.path}'
}

// Remote ingest: read the skills an MCP server advertises.
//
// The server is selected with the same flags `v mcp mount` reads. A skill is a
// directory of files whose manifest carries a SHA-256 digest and a size for
// each; a file is written only after both match, and the whole skill is staged
// in a temporary directory, so a failure halfway leaves nothing installed.

// RemoteParams is the cursor payload of the paginated Skills methods.
struct RemoteParams {
	cursor string @[omitempty]
}

// GetParams is the payload of `skills/get`.
struct GetParams {
	uri string
}

// ReadParams is the payload of `resources/read`.
struct ReadParams {
	uri string
}

// DirectoryParams is the payload of `resources/directory/read`.
struct DirectoryParams {
	uri    string
	cursor string @[omitempty]
}

// SkillsPage is one page of `skills/list`. It keeps only the fields the
// command uses, because the CacheableResult fields are absent on the older
// wire.
struct SkillsPage {
	skills      []mcp.Skill
	next_cursor string @[json: nextCursor]
}

// SkillEntry is the `skills/get` result.
struct SkillEntry {
	skill mcp.Skill
}

// DirectoryPage is one page of `resources/directory/read`.
struct DirectoryPage {
	resources   []mcp.Resource
	next_cursor string @[json: nextCursor]
}

// RemoteFile is one file a skill advertises, with what is known about its
// content. A dynamic skill's directory entries carry no digest, and may carry
// no size either.
struct RemoteFile {
	uri    string
	digest string
mut:
	size     int
	has_size bool
}

// SkillFrontmatter is the part of a SKILL.md front matter the command reads.
struct SkillFrontmatter {
	name        string
	description string
}

// connect_remote connects and initializes one server.
fn connect_remote(spec vfs.ServerSpec) !&mcp.Client {
	mut client := vfs.connect_spec(spec)!
	client.initialize() or {
		client.close()
		return err
	}
	return client
}

// target_label names a server in messages.
fn target_label(spec vfs.ServerSpec) string {
	if spec.command.len > 0 {
		return 'stdio server `${spec.command.join(' ')}`'
	}
	return spec.uri
}

// remote_skills lists every skill the server advertises, following pagination.
fn remote_skills(mut client mcp.Client) ![]mcp.Skill {
	mut all := []mcp.Skill{}
	mut cursor := ''
	mut seen := map[string]bool{}
	for {
		page := client.request[RemoteParams, SkillsPage]('skills/list', RemoteParams{
			cursor: cursor
		})!
		all << page.skills
		if page.next_cursor == '' {
			return all
		}
		if page.next_cursor in seen {
			return error('skills/list repeats the cursor `${page.next_cursor}`')
		}
		seen[page.next_cursor] = true
		cursor = page.next_cursor
	}
}

// skill_root strips the SKILL.md file name from a skill URI.
fn skill_root(uri string) string {
	if uri.ends_with('/SKILL.md') {
		return uri[..uri.len - '/SKILL.md'.len]
	}
	return uri
}

// skill_path is the URI path after `skill://`.
fn skill_path(uri string) string {
	return skill_root(uri).trim_string_left('skill://')
}

// skill_frontmatter decodes the SKILL.md front matter a server listed.
fn skill_frontmatter(skill mcp.Skill) SkillFrontmatter {
	text := skill.frontmatter.trim_space()
	if text == '' {
		return SkillFrontmatter{}
	}
	return json.decode[SkillFrontmatter](text) or { SkillFrontmatter{} }
}

// skill_name is the name a skill is known by: its front matter name, or the
// last path segment when the server did not list one.
fn skill_name(skill mcp.Skill) string {
	name := skill_frontmatter(skill).name.trim_space()
	if name != '' {
		return name
	}
	path := skill_path(skill.uri)
	index := path.last_index('/') or { return path }
	return path[index + 1..]
}

// find_advertised returns the advertised skill the user named. The full URI
// path (`project/v-lang`) matches first, so two sources advertising the same
// front matter name stay distinguishable; the bare name is accepted after that.
fn find_advertised(advertised []mcp.Skill, name string) ?mcp.Skill {
	for skill in advertised {
		if skill_path(skill.uri) == name {
			return skill
		}
	}
	for skill in advertised {
		if skill_name(skill) == name {
			return skill
		}
	}
	return none
}

// list_remote prints the skills one MCP server advertises.
fn list_remote(opts Options) Output {
	label := target_label(opts.server)
	mut client := connect_remote(opts.server) or {
		return Output{
			errors: ['v skills: could not connect to ${label}: ${err.msg()}']
			code:   1
		}
	}
	defer {
		client.close()
	}
	advertised := remote_skills(mut client) or {
		return Output{
			errors: ['v skills: ${label} did not list skills: ${err.msg()}']
			code:   1
		}
	}
	in_project := skills.installed(skills.target_dir(.project_root, opts.base))
	in_global := skills.installed(skills.target_dir(.home_dir, ''))
	mut out := Output{
		lines: ['remote: ${label}', '']
	}
	if advertised.len == 0 {
		out.lines << 'the server advertises no skills'
	}
	for skill in advertised {
		name := skill_name(skill)
		out.lines << name
		description := skill_frontmatter(skill).description.trim_space()
		if description != '' {
			out.lines << '\t${description}'
		}
		out.lines << '\t${skill.uri}'
		out.lines << '\tstatus: ${remote_marker(name, in_project, in_global)}'
	}
	return out
}

// remote_marker says where an advertised skill is already installed.
fn remote_marker(name string, in_project []string, in_global []string) string {
	mut marks := []string{}
	if name in in_project {
		marks << 'project'
	}
	if name in in_global {
		marks << 'global'
	}
	if marks.len == 0 {
		return 'not installed'
	}
	return marks.join(', ')
}

// add_remote installs the advertised skills the user named.
fn add_remote(opts Options) Output {
	label := target_label(opts.server)
	mut client := connect_remote(opts.server) or {
		return Output{
			errors: ['v skills: could not connect to ${label}: ${err.msg()}']
			code:   1
		}
	}
	defer {
		client.close()
	}
	advertised := remote_skills(mut client) or {
		return Output{
			errors: ['v skills: ${label} did not list skills: ${err.msg()}']
			code:   1
		}
	}
	mut out := Output{}
	mut failed := false
	for name in opts.names {
		found := find_advertised(advertised, name) or {
			out.errors << 'v skills: ${label} does not advertise `${name}`'
			failed = true
			continue
		}
		result := install_remote(mut client, found, opts) or {
			out.errors << 'v skills: could not install `${name}`: ${err.msg()}'
			failed = true
			continue
		}
		out.lines << report_add(result, opts.force)
	}
	if failed {
		out.code = 1
	}
	return out
}

// install_remote fetches one skill, verifies every file, and installs it.
//
// The files are staged under a temporary directory named after the skill, so
// `skills.install` sees a bundle whose directory name matches its front matter
// and does the atomic swap and provenance record it already does for a bundled
// skill. A file reaches the staging directory only after its digest and size
// matched.
fn install_remote(mut client mcp.Client, skill mcp.Skill, opts Options) !skills.InstallResult {
	name := skill_name(skill)
	skills.validate_name(name)!
	got := client.request[GetParams, SkillEntry]('skills/get', GetParams{
		uri: skill.uri
	})!
	manifest := remote_manifest(mut client, got.skill)!
	if manifest.len == 0 {
		return error('the server lists no files for `${name}`')
	}
	if manifest.len > mcp.max_skill_resources {
		return error('${manifest.len} files exceed the ${mcp.max_skill_resources} file limit')
	}
	staging := os.join_path(os.vtmp_dir(), 'vskills-${rand.uuid_v4()}')
	stage := os.join_path_single(staging, name)
	defer {
		os.rmdir_all(staging) or {}
	}
	os.mkdir_all(stage)!
	root := skill_root(got.skill.uri)
	mut seen := map[string]bool{}
	mut total := 0
	for file in manifest {
		relative := remote_relative_path(root, file.uri)!
		if relative in seen {
			return error('the manifest lists `${relative}` twice')
		}
		seen[relative] = true
		data := read_remote_file(mut client, file.uri)!
		verify_remote_file(file, data)!
		total += data.len
		if total > mcp.max_skill_bytes {
			return error('the skill is over the ${mcp.max_skill_bytes} byte limit')
		}
		destination := os.join_path(stage, relative)
		os.mkdir_all(os.dir(destination))!
		os.write_file(destination, data.bytestr())!
	}
	if skills.entry_file !in seen {
		return error('the server did not serve `${skills.entry_file}` for `${name}`')
	}
	staged := skills.Skill{
		name:      name
		directory: stage
		files:     skills.list_files(stage)
	}
	return skills.install(staged, target(opts), skills.InstallOptions{
		force:   opts.force
		dry_run: opts.dry_run
	})
}

// remote_manifest returns the files of a skill: the manifest array it was
// listed with, or, for a dynamic skill, every file found by walking its
// directory resources.
fn remote_manifest(mut client mcp.Client, skill mcp.Skill) ![]RemoteFile {
	if resources := skill.resources_array() {
		mut files := []RemoteFile{cap: resources.len}
		for resource in resources {
			files << RemoteFile{
				uri:      resource.uri
				digest:   resource.digest
				size:     resource.size
				has_size: true
			}
		}
		return files
	}
	if skill.is_dynamic() {
		return walk_remote_directories(mut client, skill_root(skill.uri))!
	}
	return error('the skill manifest is neither a file list nor "dynamic"')
}

// walk_remote_directories lists a dynamic skill by following
// `resources/directory/read` from its root. A directory is visited once, so a
// server that links one back to its parent cannot loop the walk.
fn walk_remote_directories(mut client mcp.Client, root string) ![]RemoteFile {
	mut files := []RemoteFile{}
	mut pending := [root]
	mut visited := map[string]bool{}
	for pending.len > 0 {
		dir := pending.pop()
		if dir in visited {
			continue
		}
		visited[dir] = true
		mut cursor := ''
		mut seen := map[string]bool{}
		for {
			page := client.request[DirectoryParams, DirectoryPage]('resources/directory/read',
				DirectoryParams{
					uri:    dir
					cursor: cursor
				})!
			for resource in page.resources {
				if resource.mime_type == mcp.directory_mime_type {
					pending << resource.uri
					continue
				}
				if files.len >= mcp.max_skill_resources {
					return error('the skill lists more than ${mcp.max_skill_resources} files')
				}
				mut entry := RemoteFile{
					uri: resource.uri
				}
				if size := resource.size {
					entry.size = size
					entry.has_size = true
				}
				files << entry
			}
			if page.next_cursor == '' {
				break
			}
			if page.next_cursor in seen {
				return error('resources/directory/read repeats the cursor `${page.next_cursor}`')
			}
			seen[page.next_cursor] = true
			cursor = page.next_cursor
		}
	}
	return files
}

// read_remote_file reads one skill file through `resources/read` and returns
// its bytes: the text block of a text resource, the decoded blob otherwise.
fn read_remote_file(mut client mcp.Client, uri string) ![]u8 {
	result := client.request[ReadParams, mcp.ReadResourceResult]('resources/read', ReadParams{
		uri: uri
	})!
	if result.contents.len == 0 {
		return error('resources/read returned no contents for `${uri}`')
	}
	mut block := result.contents[0]
	for content in result.contents {
		if content.uri == uri {
			block = content
			break
		}
	}
	if block.blob != '' {
		return base64.decode(block.blob)
	}
	return block.text.bytes()
}

// verify_remote_file checks the bytes against the manifest. A dynamic file
// carries nothing to check against; every advertised digest and size must
// match, and a mismatch is never written.
fn verify_remote_file(file RemoteFile, data []u8) ! {
	if file.digest != '' {
		expected := if file.digest.starts_with('sha256:') {
			file.digest
		} else {
			'sha256:${file.digest}'
		}
		actual := 'sha256:${sha256.hexhash(data.bytestr())}'
		if expected.to_lower() != actual {
			return error('digest mismatch for `${file.uri}`: expected ${expected}, got ${actual}')
		}
	}
	if file.has_size && data.len != file.size {
		return error('size mismatch for `${file.uri}`: expected ${file.size}, got ${data.len}')
	}
}

// remote_relative_path turns a file URI under the skill root into the path it
// installs at, refusing anything that could escape the staging directory.
fn remote_relative_path(root string, uri string) !string {
	if !uri.starts_with(root + '/') {
		return error('`${uri}` is outside the skill directory `${root}`')
	}
	relative := uri[root.len + 1..]
	for part in relative.split('/') {
		if part == '' || part == '.' || part == '..' || part.contains('\\') || part.contains(':') {
			return error('invalid skill file path `${relative}`')
		}
	}
	return relative
}

// HeldSkill is a skill `update` did not refresh, with the state that stopped it.
struct HeldSkill {
	name  string
	state skills.OriginState
}

// update refreshes installed skills whose bundle has changed.
//
// It acts on the `stale` state and nothing else. A skill whose files no longer
// match what was installed was edited here, and overwriting that is what
// `--force` is for; a skill with no record at all is treated the same way, so an
// installation from before provenance existed is not overwritten on a guess.
//
// Naming a skill limits the update to it. Naming none updates every installed
// skill in the chosen scope.
fn update(vroot string, opts Options) Output {
	dir := target(opts)
	installed := skills.installed(dir)
	if opts.names.len == 0 {
		if installed.len == 0 {
			return Output{
				errors: ['v skills: nothing is installed in ${dir}']
				code:   1
			}
		}
	} else {
		for name in opts.names {
			if name !in installed {
				return Output{
					errors: ['v skills: `${name}` is not installed in ${dir}; run `v skills list`']
					code:   1
				}
			}
		}
	}
	mut out := Output{}
	mut failed := false
	mut refreshed := 0
	mut held_back := []HeldSkill{}
	mut overwritten := []string{}
	for name in installed {
		if opts.names.len > 0 && name !in opts.names {
			continue
		}
		state := skills.origin_state(vroot, dir, name)
		if state == .current {
			continue
		}
		// `unknown` is a skill with no record of what was installed, so `--force`
		// covers it the same way it covers a local edit: from here the two are not
		// distinguishable, and `--force` is how the user says yes either way.
		local_changes := state == .modified || state == .unknown
		if local_changes && !opts.force {
			held_back << HeldSkill{
				name:  name
				state: state
			}
			continue
		}
		skill := skills.find(vroot, name) or {
			held_back << HeldSkill{
				name:  name
				state: .unknown
			}
			continue
		}
		// Refreshing `stale` cannot lose anything, because what is on disk is what
		// was installed. Refreshing the other two discards local work, which is why
		// it needs `--force`.
		result := skills.install(skill, dir, skills.InstallOptions{
			force:   true
			dry_run: opts.dry_run
		}) or {
			out.errors << 'v skills: could not update `${name}`: ${err.msg()}'
			failed = true
			continue
		}
		verb := if opts.dry_run {
			'would update'
		} else if local_changes {
			'overwrote local changes in'
		} else {
			'updated'
		}
		out.lines << '${name}: ${verb} ${result.written.len} file(s) at ${result.path}'
		if local_changes {
			overwritten << name
		}
		refreshed++
	}
	if refreshed == 0 && held_back.len == 0 {
		out.lines << 'every installed skill already matches its bundle'
	}
	// The two states are reported apart: one means the files here differ from the
	// installed copy, the other means nothing recorded what the installed copy was,
	// and the reader has to know which before deciding to pass `--force`.
	for held in held_back {
		reason := if held.state == .modified {
			'was edited since it was installed'
		} else {
			'has no record of what was installed, or its current files cannot be verified'
		}
		out.errors << 'v skills: `${held.name}` ${reason}, so it was not updated; ' +
			'pass --force to overwrite it with the bundled copy'
		failed = true
	}
	// Overwriting local work on request is what `--force` means, so it is not a
	// failure and does not change the exit code. The caution still goes to
	// standard error: the discarded files are gone from here.
	if overwritten.len > 0 && !opts.dry_run {
		out.errors << 'v skills: --force overwrote local changes in ' +
			overwritten.join(', ') + '; they are not recoverable from here'
	}
	if failed {
		out.code = 1
	}
	return out
}

// remove uninstalls one or more skills.
fn remove(opts Options) Output {
	if opts.names.len == 0 {
		return Output{
			errors: ['v skills: name a skill to remove; run `v skills list` to see them']
			code:   1
		}
	}
	dir := target(opts)
	mut out := Output{}
	mut failed := false
	for name in opts.names {
		if opts.dry_run {
			skills.validate_name(name) or {
				out.errors << 'v skills: could not remove `${name}`: ${err.msg()}'
				failed = true
				continue
			}
			dest := os.join_path_single(dir, name)
			if os.is_link(dest) || (os.is_dir(dest) && os.dir(os.real_path(dest)) != os.real_path(dir)) {
				out.errors << 'v skills: refusing skill path outside its immediate install directory: `${dest}`'
				failed = true
				continue
			}
			out.lines << if os.is_dir(dest) {
				'${name}: would remove ${dest}'
			} else {
				'${name}: not installed in ${dir}'
			}
			continue
		}
		result := skills.remove(dir, name) or {
			out.errors << 'v skills: could not remove `${name}`: ${err.msg()}'
			failed = true
			continue
		}
		if !result.removed {
			out.lines << '${name}: not installed in ${dir}'
			continue
		}
		out.lines << '${name}: removed ${result.path}'
	}
	if failed {
		out.code = 1
	}
	return out
}

// path_of prints where a skill is or would be installed.
fn path_of(vroot string, opts Options) Output {
	if opts.names.len != 1 {
		return Output{
			errors: ['v skills: name exactly one skill']
			code:   1
		}
	}
	name := opts.names[0]
	// The name is checked against the catalog as well, so a typo is reported here
	// instead of producing a path that does not exist.
	if skills.find(vroot, name) == none {
		return Output{
			errors: ['v skills: no bundled skill called `${name}`; run `v skills list`']
			code:   1
		}
	}
	return Output{
		lines: [os.join_path_single(target(opts), name)]
	}
}

// target returns the directory the subcommand installs into.
fn target(opts Options) string {
	return skills.target_dir(opts.scope, opts.base)
}

// find_vroot walks up from an executable to the V source tree it belongs to.
//
// The bundled skills are read from that tree rather than embedded into the
// binary, so a skill can be reviewed and diffed in the repository, and adding one
// needs no rebuild.
fn find_vroot(exe_path string) ?string {
	mut dir := os.dir(os.real_path(exe_path))
	for dir.len > 0 {
		if os.is_file(os.join_path_single(dir, 'v.mod')) && os.is_dir(os.join_path(dir,
			'vlib', 'v', 'skills'))
		{
			return dir
		}
		dir = os.parent_dir(dir)
	}
	return none
}
