// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module main

import os
import os.cmdline
import rand
import strings
import term
import time
import v.help
import v.pref
import v.scanner
import v.token
import v.cmdexec
import regex

const too_long_line_length_example = 120
const too_long_line_length_codeblock = 120
const too_long_line_length_table = 160
const too_long_line_length_link = 250
const too_long_line_length_other = 100
const term_colors = term.can_show_color_on_stderr()
const hide_warnings = '-hide-warnings' in os.args || '-w' in os.args
const show_progress = os.getenv('GITHUB_JOB') == '' && '-silent' !in os.args
const non_option_args = cmdline.only_non_options(os.args[2..])
const is_verbose = os.getenv('VERBOSE') != ''
const vcheckfolder = os.join_path(os.vtmp_dir(), 'vcheck_${os.getpid()}')
const should_autofix = os.getenv('VAUTOFIX') != '' || '-fix' in os.args
// compile the examples, but run none of them
const compile_only = '-compile-only' in os.args
const vexe = os.getenv_opt('VEXE') or { @VEXE }
const default_example_run_timeout_ms = i64(60_000)
// how long an example that asserts may run, before it is killed and reported
const example_run_timeout_ms = example_run_timeout()

// example_run_timeout reads the limit from VCHECK_MD_RUN_TIMEOUT_MS. A value that is not a whole
// number above 0 is refused: read as 0, it would mean that an example can run forever.
fn example_run_timeout() i64 {
	value := os.getenv('VCHECK_MD_RUN_TIMEOUT_MS').trim_space()
	if value == '' || compile_only {
		return default_example_run_timeout_ms
	}
	ms := value.i64()
	if ms <= 0 || ms.str() != value {
		eprintln('check-md: VCHECK_MD_RUN_TIMEOUT_MS must be a whole number of milliseconds above 0, not `${value}`')
		exit(1)
	}
	return ms
}

struct CheckResult {
pub mut:
	files    int
	lines    int
	examples int
	oks      int
	warnings int
	ferrors  int
	errors   int
}

struct VCheckIgnoreRule {
	base_dir string
	pattern  string
}

struct VCheckIgnoreContext {
	repo_root string
}

struct VCheckIgnoreMatch {
	ignore_file string
	pattern     string
}

struct MDPathScanResult {
	files   []string
	skipped int
}

fn (v1 CheckResult) + (v2 CheckResult) CheckResult {
	return CheckResult{
		files:    v1.files + v2.files
		lines:    v1.lines + v2.lines
		examples: v1.examples + v2.examples
		oks:      v1.oks + v2.oks
		warnings: v1.warnings + v2.warnings
		ferrors:  v1.ferrors + v2.ferrors
		errors:   v1.errors + v2.errors
	}
}

fn main() {
	unbuffer_stdout()
	if non_option_args.len == 0 || '-help' in os.args {
		help.print_and_exit('check-md')
	}
	if '-all' in os.args {
		println('´-all´ flag is deprecated. Please use ´v check-md .´ instead.')
		exit(1)
	}
	mut skip_line_length_check := '-skip-line-length-check' in os.args
	mut files_paths := non_option_args.clone()
	mut res := CheckResult{}
	if term_colors {
		os.setenv('VCOLORS', 'always', true)
	}
	os.mkdir_all(vcheckfolder, mode: 0o700) or {} // keep directory private
	defer {
		os.rmdir_all(vcheckfolder) or {}
	}
	mut all_mdfiles := []MDFile{}
	mut skipped_mdfiles := 0
	for i := 0; i < files_paths.len; i++ {
		file_path := files_paths[i]
		if os.is_dir(file_path) {
			scan_result := md_file_paths(file_path)
			files_paths << scan_result.files
			skipped_mdfiles += scan_result.skipped
			continue
		}
		real_path := os.real_path(file_path)
		lines := os.read_lines(real_path) or {
			eprintln('Could not read "${file_path}": ${err}')
			res.errors++
			continue
		}
		all_mdfiles << MDFile{
			skip_line_length_check: skip_line_length_check
			path:                   file_path
			lines:                  lines
		}
	}
	println('> Found: ${all_mdfiles.len} .md files. Skipped by .vcheckignore: ${skipped_mdfiles}.')
	if is_verbose {
		for idx, mdfile in all_mdfiles {
			println('> file ${idx + 1} is ${mdfile.path}')
		}
	}
	if show_progress {
		// this is intended to be replaced by the progress lines
		println('')
	}
	for idx, mut mdfile in all_mdfiles {
		mdfile.idx = idx
		mdfile.nfiles = all_mdfiles.len
		res += mdfile.check()
	}
	if res.errors == 0 && show_progress {
		clear_previous_line()
	}
	println('Checked .md files: ${res.files} | Ex.: ${res.examples} | Lines: ${res.lines} | OKs: ${res.oks} | Warnings: ${res.warnings} | Errors: ${res.errors} | Fmt errors: ${res.ferrors}')
	if res.ferrors > 0 && !should_autofix {
		println('Note: you can use `VAUTOFIX=1 v check-md file.md`, or `v check-md -fix file.md`,')
		println('      to fix the V formatting errors in the markdown code blocks, when possible.')
		println('      Run the command 2 times, to verify that all formatting errors were fixed.')
		println('Note: `v help check-md` shows a list of ```v fence keywords (for partial code).')
	}
	if res.errors > 0 {
		exit(1)
	}
}

fn md_file_paths(dir string) MDPathScanResult {
	mut files_to_check := []string{}
	mut skipped := 0
	vcheckignore := collect_vcheckignore_context(dir)
	md_files := os.walk_ext(dir, '.md')
	for file in md_files {
		nfile := file.replace('\\', '/')
		if nfile.contains_any_substr(['/thirdparty/', 'CHANGELOG', '/testdata/']) {
			continue
		}
		if skip_match := vcheckignore.skip_match(file.clone()) {
			if is_verbose {
				println('SKIP: ${vcheckignore.repo_relative_path(file.clone())} (from ${vcheckignore.repo_relative_path(skip_match.ignore_file)}: ${skip_match.pattern})')
			}
			skipped++
			continue
		}
		files_to_check << file
	}
	return MDPathScanResult{
		files:   files_to_check
		skipped: skipped
	}
}

fn collect_vcheckignore_context(cwd string) VCheckIgnoreContext {
	repo_root := find_repo_root(cwd)
	return VCheckIgnoreContext{
		repo_root: repo_root
	}
}

fn find_repo_root(cwd string) string {
	mut dir := os.real_path(cwd)
	for {
		if os.exists(os.join_path(dir, '.git')) {
			return dir
		}
		parent := os.dir(dir.clone())
		if parent == dir || parent == '' {
			return dir
		}
		dir = parent
	}
	return dir
}

fn (ctx &VCheckIgnoreContext) skip_match(file_path string) ?VCheckIgnoreMatch {
	file := os.real_path(file_path).replace('\\', '/')
	mut dir := os.dir(file.clone())
	repo_root := ctx.repo_root.replace('\\', '/')
	for {
		ignore_path := os.join_path(dir, '.vcheckignore')
		if os.is_file(ignore_path) {
			lines := os.read_lines(ignore_path) or { []string{} }
			for line in lines {
				pattern := normalize_vcheckignore_line(line)
				if pattern == '' || pattern.starts_with('#') {
					continue
				}
				if matches_vcheckignore_rule(file.clone(), VCheckIgnoreRule{
					base_dir: dir.clone()
					pattern:  pattern
				}) {
					return VCheckIgnoreMatch{
						ignore_file: ignore_path
						pattern:     pattern
					}
				}
			}
		}
		if dir.replace('\\', '/') == repo_root {
			break
		}
		parent := os.dir(dir.clone())
		if parent == dir || parent == '' {
			break
		}
		dir = parent
	}
	return none
}

fn normalize_vcheckignore_line(line string) string {
	trimmed := line.trim_space()
	if trimmed == '' {
		return ''
	}
	if comment_idx := trimmed.index('#') {
		return trimmed[..comment_idx].trim_space()
	}
	return trimmed
}

fn (ctx &VCheckIgnoreContext) repo_relative_path(file_path string) string {
	file := os.real_path(file_path).replace('\\', '/')
	root := ctx.repo_root.replace('\\', '/')
	root_prefix := root + '/'
	if file.starts_with(root_prefix) {
		return file.all_after(root_prefix)
	}
	return file
}

fn matches_vcheckignore_rule(file string, rule VCheckIgnoreRule) bool {
	base := rule.base_dir.replace('\\', '/')
	base_prefix := base + '/'
	if !file.starts_with(base_prefix) {
		return false
	}
	relative_file := file.all_after(base_prefix)
	mut pattern := rule.pattern.replace('\\', '/')
	if pattern.starts_with('!') {
		return false
	}
	mut anchored := false
	if pattern.starts_with('/') {
		anchored = true
		pattern = pattern.trim_left('/')
	}
	if pattern.ends_with('/') {
		pattern = pattern.trim_right('/')
		return matches_vcheckignore_directory_pattern(relative_file, pattern, anchored)
	}
	if anchored {
		return relative_file.match_glob(pattern)
	}
	if pattern.contains('/') {
		return relative_file.match_glob(pattern)
	}
	return os.file_name(relative_file).match_glob(pattern)
}

fn matches_vcheckignore_directory_pattern(relative_file string, pattern string, anchored bool) bool {
	mut relative_dir := os.dir(relative_file).replace('\\', '/')
	if relative_dir == '.' || relative_dir == '' {
		return false
	}
	if anchored {
		return relative_dir.match_glob(pattern) || relative_dir.match_glob(pattern + '/*')
	}
	mut candidate := relative_dir
	for {
		if candidate.match_glob(pattern) || candidate.match_glob(pattern + '/*') {
			return true
		}
		if slash_idx := candidate.index('/') {
			candidate = candidate[slash_idx + 1..]
			continue
		}
		break
	}
	return false
}

fn wprintln(s string) {
	if !hide_warnings {
		println(s)
	}
}

fn ftext(s string, cb fn (string) string) string {
	if term_colors {
		return cb(s)
	}
	return s
}

fn btext(s string) string {
	return ftext(s, term.bold)
}

fn mtext(s string) string {
	return ftext(s, term.magenta)
}

fn rtext(s string) string {
	return ftext(s, term.red)
}

fn wline(file_path string, lnumber int, column int, message string) string {
	return btext('${file_path}:${lnumber + 1}:${column + 1}:') + btext(mtext(' warn:')) + rtext(' ${message}')
}

fn eline(file_path string, lnumber int, column int, message string) string {
	return btext('${file_path}:${lnumber + 1}:${column + 1}:') + btext(rtext(' error: ${message}'))
}

const default_command = 'compile'
// keywords that change how an example is checked, without being a check themselves
const example_modifiers = ['nofmt', 'norun']
const formatted_commands = ['compile', 'cgen', 'globals', 'meta', 'live', 'shared', 'failcompile',
	'oksyntax', 'okfmt']

struct VCodeExample {
mut:
	text    []string
	command string
	sline   int
	eline   int
	indent  int
}

enum MDFileParserState {
	markdown
	vexample
	codeblock
}

struct MDFile {
	path                   string
	skip_line_length_check bool
mut:
	idx          int
	nfiles       int
	lines        []string
	examples     []VCodeExample
	current      VCodeExample
	state        MDFileParserState = .markdown
	fence_len    int
	fence_indent int

	oks      int
	warnings int
	errors   int // compilation errors + formatting errors
	ferrors  int // purely formatting errors
}

fn (mut f MDFile) progress(message string) {
	if show_progress {
		clear_previous_line()
		println('${message} | File ${f.idx + 1:3}/${f.nfiles:-3}: ${f.path}')
	}
}

struct CheckResultContext {
	path        string
	line_number int
	line        string
}

fn (mut f MDFile) wcheck(actual int, limit int, ctx CheckResultContext, msg_template string) {
	if actual > limit {
		final := msg_template.replace('@', limit.str()) + ', actual: ' + actual.str()
		wprintln(wline(ctx.path, ctx.line_number, ctx.line.runes().len, final))
		wprintln(ctx.line)
		wprintln(ftext('-'.repeat(limit) + '^', term.gray))
		f.warnings++
	}
}

fn (mut f MDFile) echeck(actual int, limit int, ctx CheckResultContext, msg_template string) {
	if actual > limit {
		final := msg_template.replace('@', limit.str()) + ', actual: ' + actual.str()
		eprintln(eline(ctx.path, ctx.line_number, ctx.line.runes().len, final))
		eprintln(ctx.line)
		eprintln(ftext('-'.repeat(limit) + '^', term.gray))
		f.errors++
	}
}

fn (mut f MDFile) check() CheckResult {
	mut anchor_data := AnchorData{}
	for j, line in f.lines {
		// f.progress('line: ${j}')
		if !f.skip_line_length_check {
			ctx := CheckResultContext{f.path.clone(), j, line.clone()}
			if f.state == .vexample {
				f.wcheck(line.runes().len, too_long_line_length_example, ctx, 'example lines must be less than @ characters')
			} else if f.state == .codeblock {
				f.wcheck(line.runes().len, too_long_line_length_codeblock, ctx, 'code lines must be less than @ characters')
			} else if line.starts_with('|') {
				f.wcheck(line.runes().len, too_long_line_length_table, ctx, 'table lines must be less than @ characters')
			} else if line.contains('http') {
				// vfmt off
				f.wcheck(line.all_after('https').runes().len, too_long_line_length_link, ctx,	'link lines must be less than @ characters')
				// vfmt on
			} else {
				f.echeck(line.runes().len, too_long_line_length_other, ctx, 'must be less than @ characters')
			}
		}
		if f.state == .markdown {
			anchor_data.add_links(j, line.clone())
			anchor_data.add_link_targets(j, line.clone())
		}

		f.parse_line(j, line)
	}
	f.check_link_target_match(anchor_data)
	f.check_examples()
	return CheckResult{
		files:    1
		lines:    f.lines.len
		examples: f.examples.len
		oks:      f.oks
		warnings: f.warnings
		errors:   f.errors
		ferrors:  f.ferrors
	}
}

fn strip_leading_spaces(line string, max_spaces int) string {
	mut stripped := 0
	for stripped < max_spaces && stripped < line.len && line[stripped] == ` ` {
		stripped++
	}
	return line[stripped..]
}

fn (mut f MDFile) parse_line(lnumber int, line string) {
	mut indent := 0
	for indent < line.len && line[indent] == ` ` {
		indent++
	}
	mut ticks := 0
	for indent + ticks < line.len && line[indent + ticks] == `\`` {
		ticks++
	}
	if f.state == .markdown {
		// CommonMark fenced code blocks allow up to 3 leading spaces.
		if indent > 3 || ticks < 3 {
			return
		}
		info := line[indent + ticks..].trim_space()
		if info.contains('`') {
			return
		}
		f.fence_len = ticks
		f.fence_indent = indent
		fields := info.fields()
		if fields.len == 0 || fields[0] != 'v' {
			f.state = .codeblock
			return
		}
		f.state = .vexample
		mut command := info[1..].trim_space()
		if command == '' {
			command = default_command
		} else if command.fields().all(it in example_modifiers) {
			command += ' ${default_command}'
		}
		f.current = VCodeExample{
			sline:   lnumber
			command: command
			indent:  indent
		}
		return
	}
	if indent <= 3 && ticks >= f.fence_len && line[indent + ticks..].trim_space() == '' {
		if f.state == .vexample {
			f.current.eline = lnumber
			f.examples << f.current
			f.current = VCodeExample{}
		}
		f.state = .markdown
		f.fence_len = 0
		f.fence_indent = 0
	} else if f.state == .vexample {
		f.current.text << strip_leading_spaces(line, f.fence_indent)
	}
}

struct Headline {
	line  int
	label string
	level int
}

struct Anchor {
	line int
}

type AnchorTarget = Anchor | Headline

struct AnchorLink {
	line  int
	label string
}

struct AnchorData {
mut:
	links            map[string][]AnchorLink
	anchors          map[string][]AnchorTarget
	heading_suffixes map[string]int
}

fn (mut ad AnchorData) add_links(line_number int, line string) {
	query := r'\[(?P<label>[^\]]+)\]\(\s*#(?P<link>[a-z0-9\-\_\x7f-\uffff]+)\)'
	mut re := regex.regex_opt(query) or { panic(err) }
	res := re.find_all_str(line)

	for elem in res {
		re.match_string(elem.clone())
		link := re.get_group_by_name(elem.clone(), 'link')
		if link !in ad.links {
			ad.links[link] = []AnchorLink{}
		}
		ad.links[link] << AnchorLink{
			line:  line_number
			label: re.get_group_by_name(elem, 'label')
		}
	}
}

fn (mut ad AnchorData) add_link_targets(line_number int, line string) {
	if line.trim_space().starts_with('#') {
		if headline_start_pos := line.index(' ') {
			headline := line.substr(headline_start_pos + 1, line.len)
			base := create_ref_link(headline.clone())
			mut link := base.clone()
			for (link in ad.heading_suffixes) {
				ad.heading_suffixes[base]++
				link = '${base}-${ad.heading_suffixes[base]}'
			}
			ad.heading_suffixes[link] = 0
			if link !in ad.anchors {
				ad.anchors[link] = []AnchorTarget{}
			}
			ad.anchors[link] << Headline{
				line:  line_number
				label: headline
				level: headline_start_pos
			}
		}
	} else {
		query := '<a\\s*id=["\'](?P<link>[a-z0-9\\-\\_\\x7f-\\uffff]+)["\']\\s*/>'
		mut re := regex.regex_opt(query) or { panic(err) }
		res := re.find_all_str(line)

		for elem in res {
			re.match_string(elem.clone())
			link := re.get_group_by_name(elem.clone(), 'link')
			if link !in ad.anchors {
				ad.anchors[link] = []AnchorTarget{}
			}
			ad.anchors[link] << Anchor{
				line: line_number
			}
		}
	}
}

fn (mut f MDFile) check_link_target_match(ad AnchorData) {
	mut checked_headlines := []string{}
	mut found_error_warning := false
	for link, linkdata in ad.links {
		if link in ad.anchors {
			checked_headlines << link.clone()
			if ad.anchors[link].len > 1 {
				found_error_warning = true
				f.errors++
				for anchordata in ad.anchors[link] {
					eprintln(eline(f.path, anchordata.line, 0, 'multiple link targets of existing link (#${link})'))
				}
			}
		} else {
			found_error_warning = true
			f.errors++
			for brokenlink in linkdata {
				eprintln(eline(f.path, brokenlink.line, 0, 'no link target found for existing link [${brokenlink.label}](#${link})'))
			}
		}
	}
	for link, anchor_lists in ad.anchors {
		if link !in checked_headlines {
			if anchor_lists.len > 1 {
				for anchor in anchor_lists {
					line := match anchor {
						Headline {
							anchor.line
						}
						Anchor {
							anchor.line
						}
					}

					wprintln(wline(f.path, line, 0, 'multiple link target for non existing link (#${link})'))
					found_error_warning = true
					f.warnings++
				}
			}
		}
	}
	if found_error_warning {
		eprintln('') // fix suppressed last error output
	}
}

// based on a reference sample md doc
// https://github.com/aheissenberger/vlang-markdown-module/blob/master/test.md
fn create_ref_link(s string) string {
	mut result := ''
	heading := s.trim_space()
	mut label := false
	mut code_ticks := 0
	mut skip_until := 0
	for i, c in heading {
		if i < skip_until {
			continue
		}
		if c == `\`` {
			skip_until = i + 1
			for skip_until < heading.len && heading[skip_until] == `\`` {
				skip_until++
			}
			ticks := skip_until - i
			if code_ticks == 0 {
				code_ticks = ticks
			} else if code_ticks == ticks {
				code_ticks = 0
			}
		} else if code_ticks == 0 && c == `[` {
			label = true
		} else if code_ticks == 0 && label && c == `]` {
			label = false
			// Keep the link text but omit the destination, including balanced parentheses.
			if i + 1 < heading.len && heading[i + 1] == `(` {
				dest := strings.find_between_pair_u8(heading[i + 1..], `(`, `)`)
				if dest.len > 0 {
					skip_until = i + dest.len + 3
				}
			}
		}
		result += match c {
			`a`...`z`, `0`...`9` {
				c.ascii_str()
			}
			`A`...`Z` {
				c.ascii_str().to_lower()
			}
			` `, `-` {
				'-'
			}
			`_` {
				'_'
			}
			else {
				if c > 127 { c.ascii_str() } else { '' }
			}
		}
	}
	return result
}

fn (mut f MDFile) debug() {
	for e in f.examples {
		eprintln('f.path: ${f.path} | example: ${e}')
	}
}

fn cmdexecute(cmd string) int {
	verbose_println(cmd)
	res := os.exec(os.split_args(cmd) or { panic(err) })
	if res.exit_code < 0 {
		return 1
	}
	if res.exit_code != 0 {
		eprint(res.output)
	}
	return res.exit_code
}

fn silent_cmdexecute(cmd string) int {
	verbose_println(cmd)
	res := os.exec(os.split_args(cmd) or { panic(err) })
	return res.exit_code
}

// example_has_assert skips comments and string contents, including multiline text.
fn example_has_assert(source string) bool {
	if !source.contains('assert') {
		return false
	}
	mut files := token.FileSet.new()
	file := files.add_file('example.v', source.len)
	mut scan := scanner.new_scanner(pref.new_preferences(), .normal)
	scan.init(file, source)
	for {
		match scan.scan() {
			.key_assert { return true }
			.eof { return false }
			else {}
		}
	}
	return false
}

// run_example runs a compiled example in the folder of the check, with an empty stdin, and
// kills it after example_run_timeout_ms, so an example that never ends fails instead of hanging.
fn run_example(efile string) os.Result {
	verbose_println(efile)
	return cmdexec.run_in_with_timeout(efile, []string{}, vcheckfolder, example_run_timeout_ms)
}

fn get_fmt_exit_code(vfile string, vexe string) int {
	return silent_cmdexecute('${os.quoted_path(vexe)} fmt -verify ${os.quoted_path(vfile)}')
}

fn (mut f MDFile) check_examples() {
	recheck_all_examples: for eidx, e in f.examples {
		if e.command == 'ignore' {
			continue
		}
		if e.command == 'wip' {
			continue
		}
		fname := os.base(f.path).replace('.md', '_md')
		uid := rand.ulid()
		cfile := os.join_path(vcheckfolder, '${uid}.c')
		vfile := os.join_path(vcheckfolder, 'check_${fname}_example_${e.sline}__${e.eline}__${uid}.v')
		efile := os.join_path(vcheckfolder, 'check_${fname}_example_${e.sline}__${e.eline}__${uid}.exe')
		mut should_cleanup_vfile := true
		// eprintln('>>> checking example ${vfile} ...')
		vcontent := e.text.join('\n') + '\n'
		os.write_file(vfile, vcontent) or { panic(err) }
		mut acommands := e.command.fields()
		mut fmt_res := 0
		if 'nofmt' !in acommands && acommands.any(it in formatted_commands) {
			fmt_res = get_fmt_exit_code(vfile, vexe)
			if fmt_res != 0 {
				f.ferrors++
			}
		}
		should_run := !compile_only && 'norun' !in acommands
		for command in acommands {
			if command in example_modifiers {
				// they change how the other keywords are checked, and are no check themselves
				continue
			}
			f.progress('OK: ${f.oks:3}, W: ${f.warnings:2}, E: ${f.errors:2}, F: ${f.ferrors:2}, ex. ${eidx + 1:3}/${f.examples.len:-3}, from line ${e.sline:4} to line ${e.eline:-4} of ${f.lines.len:-4}, command: ${command:12s}')
			match command {
				'compile' {
					res :=
						cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -o ${os.quoted_path(efile)} ${os.quoted_path(vfile)}')
					if res != 0 || fmt_res != 0 {
						if res != 0 {
							eprintln(eline(f.path, e.sline, 0, 'example failed to compile'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					if should_run && example_has_assert(vcontent) {
						// The example makes a claim with `assert`; a claim that is only
						// compiled can stop being true without anyone noticing.
						if !os.exists(efile) {
							eprintln(eline(f.path, e.sline, 0, 'example has an `assert`, but compiling it produced no executable to run; use `-compile-only` for a build that cannot run here'))
							eprintln(vcontent)
							should_cleanup_vfile = false
							f.errors++
							continue
						}
						run_time := time.new_stopwatch()
						run_res := run_example(efile)
						if run_res.exit_code != 0 {
							if run_time.elapsed().milliseconds() >= example_run_timeout_ms {
								eprintln(eline(f.path, e.sline, 0, 'example compiled, but did not finish within ${example_run_timeout_ms} ms when it was run, and was stopped (VCHECK_MD_RUN_TIMEOUT_MS changes the limit); if it cannot be run by the check, mark it `v norun`'))
							} else {
								eprintln(eline(f.path, e.sline, 0, 'example compiled, but failed when it was run (exit code ${run_res.exit_code}); if it cannot be run by the check, mark it `v norun`'))
							}
							eprint(run_res.output)
							eprintln(vcontent)
							should_cleanup_vfile = false
							f.errors++
							continue
						}
					}
					f.oks++
				}
				'cgen' {
					res :=
						cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -o ${os.quoted_path(cfile)} ${os.quoted_path(vfile)}')
					if res != 0 || fmt_res != 0 {
						if res != 0 {
							eprintln(eline(f.path, e.sline, 0, 'example failed to generate C code'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'globals' {
					res :=
						cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -enable-globals -o ${os.quoted_path(cfile)} ${os.quoted_path(vfile)}')
					if res != 0 || fmt_res != 0 {
						if res != 0 {
							eprintln(eline(f.path, e.sline, 0, '`example failed to compile with -enable-globals'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'meta' {
					res :=
						cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -o ${os.quoted_path(efile)} ${os.quoted_path(vfile)}')
					if res != 0 || fmt_res != 0 {
						if res != 0 {
							eprintln(eline(f.path, e.sline, 0, 'example failed to compile'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'live' {
					res :=
						cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -live -o ${os.quoted_path(cfile)} ${os.quoted_path(vfile)}')
					if res != 0 || fmt_res != 0 {
						if res != 0 {
							eprintln(eline(f.path, e.sline, 0, 'example failed to compile with -live'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'shared' {
					res :=
						cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -shared -o ${os.quoted_path(cfile)} ${os.quoted_path(vfile)}')
					if res != 0 || fmt_res != 0 {
						if res != 0 {
							eprintln(eline(f.path, e.sline, 0, 'module example failed to compile with -shared'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'failcompile' {
					res :=
						silent_cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -o ${os.quoted_path(cfile)} ${os.quoted_path(vfile)}')
					if res == 0 || fmt_res != 0 {
						if res == 0 {
							eprintln(eline(f.path, e.sline, 0, '`failcompile` example compiled'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'oksyntax' {
					res :=
						cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -check-syntax ${os.quoted_path(vfile)}')
					if res != 0 || fmt_res != 0 {
						if res != 0 {
							eprintln(eline(f.path, e.sline, 0, '`oksyntax` example with invalid syntax'))
						}
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'okfmt' {
					if fmt_res != 0 {
						f.report_not_formatted_example_if_needed(e, fmt_res, vfile) or {
							unsafe {
								goto recheck_all_examples
							}
						}
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				'badsyntax' {
					res :=
						silent_cmdexecute('${os.quoted_path(vexe)} -w -Wfatal-errors -check-syntax ${os.quoted_path(vfile)}')
					if res == 0 {
						eprintln(eline(f.path, e.sline, 0, '`badsyntax` example can be parsed fine'))
						eprintln(vcontent)
						should_cleanup_vfile = false
						f.errors++
						continue
					}
					f.oks++
				}
				// mark the example as playable inside docs
				'play' {}
				// same as play, but run example as a test
				'play-test' {}
				'mod' {}
				else {
					eprintln(eline(f.path, e.sline, 0, 'unrecognized command: "${command}", use one of: wip/ignore/compile/failcompile/okfmt/nofmt/norun/oksyntax/badsyntax/cgen/globals/live/meta/shared'))
					should_cleanup_vfile = false
					f.errors++
				}
			}
		}
		os.rm(cfile) or {}
		os.rm(efile) or {}
		if should_cleanup_vfile {
			os.rm(vfile) or { panic(err) }
		}
	}
}

fn verbose_println(message string) {
	if is_verbose {
		println(message)
	}
}

fn clear_previous_line() {
	if is_verbose {
		return
	}
	term.clear_previous_line()
}

fn (mut f MDFile) report_not_formatted_example_if_needed(e VCodeExample, fmt_res int, vfile string) ! {
	if fmt_res == 0 {
		return
	}
	eprintln(eline(f.path, e.sline, 0, 'example is not formatted'))
	if !should_autofix {
		return
	}
	f.autofix_example(e, vfile) or {
		if err is ExampleWasRewritten {
			eprintln('>> f.path: ${f.path} | example from ${e.sline} to ${e.eline} was re-formatted by vfmt')
			return err
		}
		eprintln('>> f.path: ${f.path} | encountered error while autofixing the example: ${err}')
	}
}

struct ExampleWasRewritten {
	Error
}

fn (mut f MDFile) autofix_example(e &VCodeExample, vfile string) ! {
	eprintln('>>> AUTOFIXING f.path: ${f.path} | e.sline: ${e.sline} | vfile: ${vfile}')
	res := cmdexecute('${os.quoted_path(vexe)} fmt -w ${os.quoted_path(vfile)}')
	if res != 0 {
		return error('could not autoformat the example')
	}
	formatted_content_lines := os.read_lines(vfile) or { return }
	// Preserve untouched lines verbatim, including the final newline if present.
	raw := os.read_file(f.path)!
	mut pos := 0
	mut start := 0
	mut newline := ''
	for i in 0 .. e.eline {
		pos += f.lines[i].len
		if pos >= raw.len || raw[pos] !in [`\r`, `\n`] {
			return error('Markdown line boundaries changed')
		}
		end := if raw[pos] == `\r` && pos + 1 < raw.len && raw[pos + 1] == `\n` {
			pos + 2
		} else {
			pos + 1
		}
		if i == e.sline {
			newline = raw[pos..end]
			start = end
		}
		pos = end
	}
	replacement := if formatted_content_lines.len == 0 {
		''
	} else if e.indent > 0 {
		prefix := ' '.repeat(e.indent)
		formatted_content_lines.map(if it == '' { '' } else { prefix + it }).join(newline.clone()) +
			newline
	} else {
		formatted_content_lines.join(newline) + newline
	}
	f.update_examples(raw[..start] + replacement + raw[pos..])!
	os.rm(vfile) or {}
	f.examples = f.examples.filter(it.sline >= e.sline)
	return ExampleWasRewritten{}
}

fn (mut f MDFile) update_examples(contents string) ! {
	os.write_file(f.path, contents)!
	f.lines = contents.split_into_lines()
	f.examples = []
	f.current = VCodeExample{}
	f.state = .markdown
	f.fence_len = 0
	f.fence_indent = 0
	for j, line in f.lines {
		f.parse_line(j, line)
	}
}
