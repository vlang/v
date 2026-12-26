module main

import mcp
import os

// These tests build a small tree under the V temp directory: document
// discovery needs real files, and nothing outside that tree is touched.

// resource_test_fixture creates a fresh workspace tree named `name` and returns
// its real path.
fn resource_test_fixture(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'vmcp resource test ${name} ${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	resource_test_write(root, 'top.md', '# top\n')!
	resource_test_write(root, 'docs/intro.md', '# intro\n')!
	resource_test_write(root, 'docs/guide.md', '# guide\n')!
	resource_test_write(root, 'docs/nested/deep.md', '# deep\n')!
	resource_test_write(root, 'docs/.hidden.md', '# hidden\n')!
	resource_test_write(root, 'docs/notes.txt', 'notes\n')!
	resource_test_write(root, '.dotfile.md', '# dot\n')!
	resource_test_write(root, '.git/config.md', '# git\n')!
	return os.real_path(root)
}

// resource_test_write writes one fixture file, creating its directories.
fn resource_test_write(root string, relative string, contents string) ! {
	path := os.join_path(root, relative)
	os.mkdir_all(os.dir(path))!
	os.write_file(path, contents)!
}

// resource_test_uris is the URI list of discovered documents, for exact set
// assertions.
fn resource_test_uris(docs []ProjectDoc) []string {
	return docs.map(it.uri)
}

fn test_resource_glob_match_matrix() {
	// Literals match exactly.
	assert glob_match('v://version', 'v://version', 0, false)
	assert !glob_match('v://version', 'v://versions', 0, false)
	assert glob_match('docs/a.md', 'docs/a.md', `/`, false)
	assert !glob_match('docs/a.md', 'docs/b.md', `/`, false)

	// `*` stays inside one segment in path mode, and crosses everything in URI
	// mode, where there is no separator.
	assert glob_match('docs/*.md', 'docs/a.md', `/`, false)
	assert !glob_match('docs/*.md', 'docs/sub/a.md', `/`, false)
	assert glob_match('v://help/*', 'v://help/test', 0, false)
	assert glob_match('v://help/*', 'v://help/a/b', 0, false)
	assert glob_match('v://*', 'v://docs/language', 0, false)
	assert !glob_match('v://help/*', 'v://docs/language', 0, false)

	// `?` is exactly one character, and never a separator in path mode.
	assert glob_match('a?c', 'abc', `/`, false)
	assert !glob_match('a?c', 'ac', `/`, false)
	assert !glob_match('a?c', 'abbc', `/`, false)
	assert !glob_match('a?c', 'a/c', `/`, false)
	assert glob_match('a?c', 'a/c', 0, false)

	// `**` crosses separators, and `**/` may match zero segments.
	assert glob_match('docs/**', 'docs/a/b.md', `/`, false)
	assert glob_match('**/*.md', 'a.md', `/`, false)
	assert glob_match('**/*.md', 'x/y/a.md', `/`, false)
	assert !glob_match('**/*.md', 'x/y/a.txt', `/`, false)
	assert glob_match('a/**/b', 'a/b', `/`, false)
	assert glob_match('a/**/b', 'a/x/y/b', `/`, false)
	assert !glob_match('a/**/b', 'a/x/y/c', `/`, false)

	// With `period`, a wildcard refuses a leading-dot segment.
	assert !glob_match('docs/**', 'docs/.hidden', `/`, true)
	assert !glob_match('docs/*', 'docs/.hidden', `/`, true)
	assert !glob_match('docs/?hidden', 'docs/.hidden', `/`, true)
	assert glob_match('docs/.*', 'docs/.hidden', `/`, true)
	assert glob_match('docs/.hidden', 'docs/.hidden', `/`, true)
	assert glob_match('docs/**', 'docs/.hidden', `/`, false)

	// matches_resource is any-of over the patterns, matched as URIs.
	assert matches_resource(['v://help/*'], 'v://help/test')
	assert matches_resource(['v://docs/*', 'v://help/*'], 'v://help/fmt')
	assert !matches_resource(['v://help/*'], 'v://docs/language')
	assert !matches_resource([], 'v://version')
}

fn test_resource_selection_parsing() {
	defaults := parse_resource_selection([], [], false) or { panic(err) }
	assert defaults.patterns == resource_defaults, '${defaults.patterns}'
	assert defaults.docs.len == 0
	assert !defaults.explicit

	with_docs := parse_resource_selection([], ['docs', 'README.md'], false) or { panic(err) }
	assert with_docs.patterns == resource_defaults
	assert with_docs.docs == ['docs', 'README.md']

	// A bare value is a help topic; a full URI is kept as it is.
	topic := parse_resource_selection(['test'], [], false) or { panic(err) }
	assert topic.patterns == ['v://help/test']
	assert topic.explicit
	uri := parse_resource_selection(['v://docs/*'], [], false) or { panic(err) }
	assert uri.patterns == ['v://docs/*']

	// `all` is every pattern, `none` is no pattern at all.
	everything := parse_resource_selection(['all'], [], false) or { panic(err) }
	assert everything.patterns == ['*']
	nothing := parse_resource_selection(['none'], [], false) or { panic(err) }
	assert nothing.patterns.len == 0
	assert nothing.explicit

	// `--no-resources` publishes no built-in resource but keeps the documents.
	quiet := parse_resource_selection([], ['docs'], true) or { panic(err) }
	assert quiet.patterns.len == 0
	assert quiet.docs == ['docs']

	// `--no-resources` and `--resource` contradict each other.
	if selection := parse_resource_selection(['v://version'], [], true) {
		assert false, '--no-resources with --resource must fail: ${selection.patterns}'
	} else {
		assert err.msg().contains('--no-resources'), err.msg()
	}
	// `none` cannot be mixed with a pattern, and an empty value is no pattern.
	for values in [['none', 'v://version'], ['v://version', 'none'], [''], ['   ']] {
		if selection := parse_resource_selection(values, [], false) {
			assert false, '--resource ${values} must be rejected: ${selection.patterns}'
		} else {
			assert err.msg() != '', '${values} must say why it is rejected'
		}
	}
}

fn test_resource_uri_path_encoding() {
	// Unreserved characters and the separator stay literal.
	assert encode_uri_path('docs/a-b_c.d~e/f.md') == 'docs/a-b_c.d~e/f.md'
	// Everything else is percent-encoded with uppercase hex.
	assert encode_uri_path('docs/a b.md') == 'docs/a%20b.md'
	assert encode_uri_path('docs/a#b.md') == 'docs/a%23b.md'
	assert encode_uri_path('docs/100%.md') == 'docs/100%25.md'
	assert encode_uri_path('docs/a?b.md') == 'docs/a%3Fb.md'
	// A multibyte character is encoded byte by byte.
	assert encode_uri_path([u8(0xC3), u8(0xA9)].bytestr()) == '%C3%A9'
}

fn test_project_docs_discovery() {
	root := resource_test_fixture('discovery')!
	defer {
		os.rmdir_all(root) or {}
	}
	ws := new_workspace(@VEXEROOT, root, false)

	// A directory spec selects everything below it, like `docs/**`: hidden
	// entries need a spec that names them, such as the dotfile case below.
	directory := discover_project_docs(ws, ['docs'])!
	assert resource_test_uris(directory) == [
		'v://project/docs/guide.md',
		'v://project/docs/intro.md',
		'v://project/docs/nested/deep.md',
		'v://project/docs/notes.txt',
	]
	intro_docs := directory.filter(it.relative == 'docs/intro.md')
	assert intro_docs.len == 1, '${intro_docs.len} documents claim to be docs/intro.md'
	intro := intro_docs[0]
	assert intro.path == os.join_path(root, 'docs', 'intro.md'), intro.path
	assert intro.title == 'docs/intro.md', intro.title

	// A single-segment glob stays in one directory and skips dotfiles.
	globbed := discover_project_docs(ws, ['docs/*.md'])!
	assert resource_test_uris(globbed) == [
		'v://project/docs/guide.md',
		'v://project/docs/intro.md',
	]

	// `**` crosses directories but still does not match a leading dot.
	recursive := discover_project_docs(ws, ['**/*.md'])!
	assert resource_test_uris(recursive) == [
		'v://project/docs/guide.md',
		'v://project/docs/intro.md',
		'v://project/docs/nested/deep.md',
		'v://project/top.md',
	]

	// An explicit dotfile is a literal path, so the period rule does not apply.
	dotfile := discover_project_docs(ws, ['.dotfile.md'])!
	assert resource_test_uris(dotfile) == ['v://project/.dotfile.md']

	// An ignored directory contributes nothing, even when named directly.
	ignored := discover_project_docs(ws, ['.git'])!
	assert ignored.len == 0, 'a file under an ignored directory must not be discovered'

	// The same document selected twice is published once.
	deduped := discover_project_docs(ws, ['docs/intro.md', 'docs'])!
	assert deduped.len == directory.len

	// A spec may not leave the workspace root.
	if docs := discover_project_docs(ws, ['../outside.md']) {
		assert false, 'a .. segment must be rejected: ${docs.len} documents'
	} else {
		assert err.msg().contains('workspace root'), err.msg()
	}
	absolute := os.join_path(root, 'docs', 'intro.md')
	if docs := discover_project_docs(ws, [absolute]) {
		assert false, 'an absolute spec must be rejected: ${docs.len} documents'
	} else {
		assert err.msg().contains('relative'), err.msg()
	}

	// The built-in catalog is anchored at the V tree, not the workspace: the
	// version, the default help topic and the language reference are candidates.
	catalogue := resource_candidates(ws)
	candidates := catalogue.map(it.uri)
	assert 'v://version' in candidates
	assert 'v://help/default' in candidates
	assert 'v://docs/language' in candidates
}

fn test_project_doc_read_guards() {
	root := resource_test_fixture('guards')!
	defer {
		os.rmdir_all(root) or {}
	}
	// A normal document is served with its URI, type and text.
	handler := project_doc_handler(root, 'v://project/docs/intro.md', 'docs/intro.md',
		os.join_path(root, 'docs', 'intro.md'))
	served := handler(mcp.Context{}, 'v://project/docs/intro.md') or { panic(err) }
	assert served.contents.len == 1
	content := served.contents[0]
	assert content.uri == 'v://project/docs/intro.md', content.uri
	assert content.mime_type == 'text/markdown', content.mime_type
	assert content.text == '# intro\n', content.text

	// A path outside the root is refused even when the handler is called
	// directly instead of through the server.
	outside := os.join_path(os.vtmp_dir(), 'vmcp resource test outside ${os.getpid()}.md')
	os.write_file(outside, 'outside\n')!
	defer {
		os.rm(outside) or {}
	}
	outside_handler := project_doc_handler(root, 'v://project/outside.md', 'outside.md',
		outside)
	if outside_result := outside_handler(mcp.Context{}, '') {
		assert false, 'a path outside the root must be refused: ${outside_result.contents}'
	} else {
		assert err.msg().contains('outside the workspace root'), err.msg()
	}

	// A binary file is refused before its body is served.
	binary := os.join_path(root, 'docs', 'binary.md')
	os.write_file(binary, 'text\x00more\n')!
	binary_handler := project_doc_handler(root, 'v://project/docs/binary.md', 'docs/binary.md',
		binary)
	if binary_result := binary_handler(mcp.Context{}, '') {
		assert false, 'a file with a NUL byte must be refused: ${binary_result.contents}'
	} else {
		assert err.msg().contains('not a text file'), err.msg()
	}
}

fn test_resource_mime_types() {
	assert mime_of('notes.md') == 'text/markdown'
	assert mime_of('data.json') == 'application/json'
	assert mime_of('page.html') == 'text/html'
	assert mime_of('feed.xml') == 'application/xml'
	assert mime_of('notes.txt') == 'text/plain'
	// The extension is matched case-insensitively; no extension is plain text.
	assert mime_of('UPPER.MD') == 'text/markdown'
	assert mime_of('Makefile') == 'text/plain'
}
