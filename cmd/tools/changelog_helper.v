module main

import encoding.utf8
import os
import time

const changelog_path = 'CHANGELOG.md'
const heading_prefix = '## V '

enum Category {
	improvements
	interpreter
	breaking
	checker
	parser
	compiler_internals
	stdlib
	web
	orm
	db
	cgen
	js_backend
	comptime
	vfmt
	tools
	os_support
	examples
}

const category_titles = {
	Category.improvements: 'Improvements in the language'
	.interpreter:          'V interpreter'
	.breaking:             'Breaking changes'
	.checker:              'Checker improvements/fixes'
	.parser:               'Parser improvements'
	.compiler_internals:   'Compiler internals'
	.stdlib:               'Standard library'
	.web:                  'Web and networking'
	.orm:                  'ORM'
	.db:                   'Database drivers'
	.cgen:                 'C backend'
	.js_backend:           'JavaScript backend'
	.comptime:             'Comptime'
	.vfmt:                 'vfmt'
	.tools:                'Tools'
	.os_support:           'Operating system support'
	.examples:             'Examples'
}

fn main() {
	if os.args.len != 2 || !is_version(os.args[1]) {
		eprintln('Usage: ./v run cmd/tools/changelog_helper.v 0.5.3')
		exit(1)
	}
	update_changelog(os.args[1]) or {
		eprintln(err)
		exit(1)
	}
}

fn is_version(version string) bool {
	parts := version.split('.')
	return parts.len == 3 && parts.all(it != '' && it.bytes().all(it.is_digit()))
}

fn update_changelog(version string) ! {
	heading := heading_prefix + version
	original := os.read_file(changelog_path)!
	// A release can be started with a TODO heading, or generated directly.
	old_changelog := if original.all_before('\n').trim_space() == '${heading} TODO' {
		original.all_after('\n').trim_left('\r\n')
	} else {
		original
	}
	if old_changelog.split_into_lines().any(it.trim_space() == heading) {
		return error('${changelog_path} already contains ${heading}')
	}
	previous := old_changelog.all_before('\n').trim_space()
	if !previous.starts_with(heading_prefix) || !is_version(previous[heading_prefix.len..]) {
		return error('Expected the previous release heading at the top of ${changelog_path}')
	}
	previous_tag := 'refs/tags/${previous[heading_prefix.len..]}'
	ancestor := os.exec(['git', 'merge-base', '--is-ancestor', previous_tag, 'HEAD'])
	if ancestor.exit_code != 0 {
		return error('Previous release tag ${previous_tag} must exist in the history of HEAD.\n${ancestor.output}')
	}
	log := os.exec([
		'git',
		'log',
		'--reverse',
		'--no-merges',
		'--no-renames',
		'--no-show-signature',
		'--name-only',
		'-z',
		'--format=tformat:%x00%h %s',
		'${previous_tag}..HEAD',
		'--',
	])
	if log.exit_code != 0 {
		return error(log.output)
	}
	mut entries := map[Category][]string{}
	mut seen := map[string]bool{}
	mut commits := 0
	// Git inserts a NUL before each header, plus one after each subject and path.
	for record in log.output.trim_left('\x00').split('\x00\x00') {
		if record == '' {
			continue
		}
		commits++
		fields := record.split('\x00')
		subject := clean_subject(fields[0].all_after(' '))
		if subject == '' || is_housekeeping_subject(subject) {
			continue
		}
		mut category := ?Category(none)
		for i, field in fields[1..] {
			path := if i == 0 { field.trim_string_left('\n') } else { field }
			if path != '' && !is_maintenance_path(path) {
				category = category_for_path(path)
				break
			}
		}
		if path_category := category {
			key := subject.to_lower()
			if key !in seen {
				seen[key] = true
				entries[category_for_subject(subject) or { path_category }] << wrap_entry(subject)
			}
		}
	}
	if seen.len == 0 {
		return error('No release entries found after ${previous_tag}')
	}
	mut sections := [heading, '*${time.now().custom_format('D MMM YYYY')}*']
	$for value in Category.values {
		lines := entries[Category(value.value)]
		if lines.len > 0 {
			sections << '#### ${category_titles[Category(value.value)]}\n\n${lines.join('\n')}'
		}
	}
	os.write_file(changelog_path, sections.join('\n\n') + '\n\n' + old_changelog)!
	println('Wrote ${seen.len} entries from ${commits} commits to ${changelog_path}.')
}

fn clean_subject(subject string) string {
	return subject.runes().filter(!utf8.is_control(it) && it != 0xfeff
		&& !(it >= 0x200b && it <= 0x200f) && !(it >= 0x202a && it <= 0x202e)
		&& !(it >= 0x2060 && it <= 0x206f)).string().trim_space()
}

fn is_housekeeping_subject(subject string) bool {
	lower := subject.to_lower()
	message := if lower.contains(': ') { lower.all_after(': ') } else { lower }
	return message in ['fixes', 'ok', 'vfmt', 'fmt files', 'format files', 'formatting', 'cleanup',
		'clean up', 'typo', 'typos']
		|| message.starts_with('fix typo') || message.starts_with('fix a typo')
		|| message.starts_with('run vfmt') || lower.starts_with('build(deps): bump actions/')
}

fn is_maintenance_path(path string) bool {
	name := path.all_after_last('/').to_lower()
	if path.starts_with('.github/') || path.starts_with('ci/') || path.starts_with('doc/')
		|| name.ends_with('.md') || name.ends_with('.vv') || path in ['.gitignore', '.gitattributes',
		'.editorconfig', '.vcheckignore', 'vlib/v/test_passes.txt', 'vlib/v/test_all.vsh'] {
		return true
	}
	for part in path.split('/') {
		if part in ['tests', 'testdata', 'test_data', 'fixtures', 'slow_tests', 'compiler_tests',
			'bench', 'benchmarks'] {
			return true
		}
	}
	stem := name.all_before('.')
	if name.ends_with('.v') && (stem.ends_with('_test') || stem.ends_with('_bench')) {
		return true
	}
	if name.ends_with('.v') && stem.contains('_test_') {
		return stem.all_after_last('_test_') in ['android', 'darwin', 'default', 'freebsd', 'ios',
			'linux', 'macos', 'netbsd', 'nix', 'openbsd', 'solaris', 'windows']
	}
	return false
}

fn category_for_path(path string) Category {
	return match true {
		path.starts_with('vlib/v/checker/'), path.starts_with('vlib/v/types/') { .checker }
		path.starts_with('vlib/v/parser/'), path.starts_with('vlib/v/ast/') { .parser }
		path.starts_with('vlib/v/eval/') { .interpreter }
		path.starts_with('vlib/v/gen/c/') { .cgen }
		path.starts_with('vlib/v/gen/js/') { .js_backend }
		path.starts_with('vlib/v/comptime/') { .comptime }
		path.starts_with('vlib/v/fmt/'), path == 'cmd/tools/vfmt.v' { .vfmt }
		path.starts_with('vlib/v/'), path.starts_with('cmd/v/') { .compiler_internals }
		path.starts_with('vlib/orm/') { .orm }
		path.starts_with('vlib/db/') { .db }
		path.starts_with('vlib/net/'), path.starts_with('vlib/veb/'), path.starts_with('vlib/fasthttp/'),
		path.starts_with('vlib/picoev/'), path.starts_with('vlib/x/sessions/') {
			.web
		}
		path.starts_with('examples/') { .examples }
		path.starts_with('vlib/') { .stdlib }
		else { .tools }
	}
}

fn category_for_subject(subject string) ?Category {
	lower := subject.to_lower()
	if !lower.contains(': ') {
		return none
	}
	scope := lower.all_before(': ')
	if scope.ends_with('!') || scope in ['breaking', 'breaking change'] {
		return .breaking
	}
	if lower.contains(': comptime ') {
		return .comptime
	}
	return match scope.all_before(',') {
		'v', 'language' { .improvements }
		'eval', 'v2.eval' { .interpreter }
		'checker', 'types' { .checker }
		'parser', 'v.parser', 'ast' { .parser }
		'cgen', 'v.gen.c', 'gen/c' { .cgen }
		'js', 'jsgen', 'v.gen.js' { .js_backend }
		'comptime' { .comptime }
		'orm' { .orm }
		'db', 'pg', 'mysql' { .db }
		'veb', 'net', 'http', 'websocket', 'fasthttp', 'picoev', 'http/3 (quic) foundation' { .web }
		'fmt', 'vfmt' { .vfmt }
		'tools', 'release', 'vpm', 'vup', 'vdoc', 'vtest', 'testing' { .tools }
		'android', 'freebsd', 'macos', 'msvc', 'openbsd', 'termux', 'windows' { .os_support }
		'example', 'examples' { .examples }
		else { none }
	}
}

fn wrap_entry(subject string) string {
	mut remaining := '- ' + subject
	mut lines := []string{}
	for remaining.len > 100 {
		end := remaining[..101].last_index(' ') or { break }
		if end < 3 {
			break
		}
		lines << remaining[..end].trim_right(' ')
		remaining = '  ' + remaining[end + 1..].trim_left(' ')
	}
	lines << remaining
	return lines.join('\n')
}
